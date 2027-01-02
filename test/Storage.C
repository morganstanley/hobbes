
#include <hobbes/hobbes.H>
#include <hobbes/db/file.H>
#include <hobbes/db/cbindings.H>
#include <hobbes/db/series.H>
#include <hobbes/db/signals.H>
#include <hobbes/fregion.H>
#include <hobbes/cfregion.H>
#include <hobbes/storage.H>
#include <hobbes/slmap.H>
#include "test.H"

#include <algorithm>
#include <atomic>
#include <chrono>
#include <cmath>
#include <csignal>
#include <cstddef>
#include <cstdlib>
#include <cstring>
#include <exception>
#include <filesystem>
#include <fstream>
#include <functional>
#include <future>
#include <iostream>
#include <limits>
#include <memory>
#include <sstream>
#include <sys/file.h>
#include <sys/resource.h>
#include <sys/stat.h>
#include <sys/wait.h>
#include <thread>
#include <unwind.h>

#include <fcntl.h>
#include <pthread.h>
#include <sys/socket.h>
#include <unistd.h>

using namespace hobbes;
static cc& c() { static cc x; return x; }

// closes a descriptor on every way out of a test, including a failed EXPECT
// (which throws)
struct FdCloser {
  int fd;
  explicit FdCloser(int fd) : fd(fd) { }
  ~FdCloser() { reset(); }
  FdCloser(const FdCloser&) = delete;
  FdCloser& operator=(const FdCloser&) = delete;
  void reset() {
    if (fd >= 0) {
      close(fd);
      fd = -1;
    }
  }
};

// run mqread(fd, buf, len) on its own thread, return whether it threw, and
// fail (instead of hanging the suite) if it doesn't finish in time: a read
// that spins on end of stream can't be interrupted, so the guard shuts the
// socket down (waking a read() blocked on it) and then swaps fd for a
// descriptor that can't be read, which makes any later read() fail
//
// 'started' is set by the reader thread just before it calls mqread
static bool mqreadThrowsOnThread(int fd, uint8_t* buf, size_t len, const std::function<void(std::thread&)>& during, bool* timedOut, std::atomic<bool>* started = nullptr) {
  std::promise<bool> done;
  auto finished = done.get_future();
  std::thread reader([&]() {
    try {
      if (started != nullptr) {
        started->store(true);
      }
      storage::mqread(fd, buf, len);
      done.set_value(false);
    } catch (std::exception&) {
      done.set_value(true);
    }
  });
  during(reader);
  *timedOut = finished.wait_for(std::chrono::seconds(5)) != std::future_status::ready;
  if (*timedOut) {
    shutdown(fd, SHUT_RDWR);
    int w = open("/dev/null", O_WRONLY);
    if (w < 0 || dup2(w, fd) < 0) {
      // without the swap a spinning reader can't be stopped, and joining it
      // would hang the suite
      std::abort();
    }
    close(w);
  }
  reader.join();
  return finished.get();
}

TEST(Storage, MQReadFailsOnEndOfStream) {
  int fds[2] = {-1, -1};
  EXPECT_EQ(socketpair(AF_UNIX, SOCK_STREAM, 0, fds), 0);
  FdCloser rd(fds[0]), wr(fds[1]);

  // the peer sends part of what is expected and then closes
  const uint8_t part[3] = {1, 2, 3};
  ssize_t wrote = write(fds[1], part, sizeof(part));
  wr.reset();
  EXPECT_EQ(wrote, static_cast<ssize_t>(sizeof(part)));

  uint8_t buf[8] = {};
  bool timedOut = false;
  bool threw = mqreadThrowsOnThread(fds[0], buf, sizeof(buf), [](std::thread&) {}, &timedOut);

  EXPECT_FALSE(timedOut);
  EXPECT_TRUE(threw);
}

// counts the signals the reader thread has handled (a lock-free atomic is safe
// to touch from a signal handler)
static_assert(ATOMIC_INT_LOCK_FREE == 2, "the signal handler needs std::atomic<int> to be lock-free");
static std::atomic<int> mqreadSignals{0};
static void countSignal(int) { mqreadSignals.fetch_add(1); }

// installs a handler for a signal, and puts back what was there before on
// every way out of a test, including a failed EXPECT (which throws)
struct SignalHandlerScope {
  int sig;
  struct sigaction old;
  bool installed;
  SignalHandlerScope(int sig, void (*handler)(int), int flags) : sig(sig), installed(false) {
    struct sigaction sa;
    memset(&sa, 0, sizeof(sa));
    sa.sa_handler = handler;
    sigemptyset(&sa.sa_mask);
    sa.sa_flags = flags;
    installed = sigaction(sig, &sa, &old) == 0;
  }
  ~SignalHandlerScope() {
    if (installed) {
      sigaction(sig, &old, nullptr);
    }
  }
  SignalHandlerScope(const SignalHandlerScope&) = delete;
  SignalHandlerScope& operator=(const SignalHandlerScope&) = delete;
};

TEST(Storage, MQReadRetriesInterruptedReads) {
  int fds[2] = {-1, -1};
  EXPECT_EQ(socketpair(AF_UNIX, SOCK_STREAM, 0, fds), 0);
  FdCloser rd(fds[0]), wr(fds[1]);

  // without SA_RESTART, a signal delivered while the reader is blocked makes
  // its read() fail with EINTR, having read nothing
  SignalHandlerScope handler(SIGUSR1, &countSignal, 0);
  EXPECT_TRUE(handler.installed);

  // the reader can't be seen to be blocked in read(), only to have reached the
  // call to mqread. So nothing is written until it has handled this many
  // signals after that point, sent 20ms apart: the first could land in the
  // instant between 'started' and read(), but the reader has nothing else to
  // do in the 20ms before each later one than to block in read()
  const int wantSignals = 3;

  const uint8_t msg[8] = {1, 2, 3, 4, 5, 6, 7, 8};
  uint8_t buf[8] = {};
  bool timedOut = false;
  bool sawStart = false;
  int delivered = 0;
  ssize_t wrote = 0;
  std::atomic<bool> started{false};
  bool threw = mqreadThrowsOnThread(fds[0], buf, sizeof(buf), [&](std::thread& reader) {
    // (no EXPECT here: a failure would throw past the unjoined reader, so
    // every wait is bounded and what happened is checked afterwards)
    for (int k = 0; k < 5000 && !started.load(); ++k) {
      std::this_thread::sleep_for(std::chrono::milliseconds(1));
    }
    sawStart = started.load();

    const int base = mqreadSignals.load();
    for (int k = 0; sawStart && k < 100 && mqreadSignals.load() - base < wantSignals; ++k) {
      std::this_thread::sleep_for(std::chrono::milliseconds(20));
      const int before = mqreadSignals.load();
      if (pthread_kill(reader.native_handle(), SIGUSR1) != 0) {
        break;
      }
      // the handler runs on the reader; give it up to 500ms to do so. If it
      // doesn't, the reader has gone (mqread gave up early) and no later
      // signal will be handled either
      for (int j = 0; j < 500 && mqreadSignals.load() == before; ++j) {
        std::this_thread::sleep_for(std::chrono::milliseconds(1));
      }
      if (mqreadSignals.load() == before) {
        break;
      }
    }
    delivered = mqreadSignals.load() - base;

    // only now is there anything to read
    wrote = write(fds[1], msg, sizeof(msg));
  }, &timedOut, &started);

  EXPECT_TRUE(sawStart);
  EXPECT_TRUE(delivered >= wantSignals);
  EXPECT_EQ(wrote, static_cast<ssize_t>(sizeof(msg)));
  EXPECT_FALSE(timedOut);
  EXPECT_FALSE(threw);
  EXPECT_EQ(memcmp(buf, msg, sizeof(msg)), 0);
}

TEST(Storage, ReflectDecoderRejectsTruncationAndDepth) {
  ty::bytes truncated(1, 0);
  EXPECT_EXCEPTION(ty::decode(truncated));

  ty::bytes deep;
  for (size_t i = 0; i <= ty::maxReflectDecodeDepth; ++i) {
    ty::w(PRIV_HPPF_TYCTOR_ARR, &deep);
  }
  ty::bytes leaf = ty::encoding(ty::prim("int"));
  deep.insert(deep.end(), leaf.begin(), leaf.end());
  EXPECT_EXCEPTION(ty::decode(deep));
}

TEST(Storage, ReflectDecoderReadsAnEmptyNameAtTheEndOfTheBuffer) {
  // an empty string that is the last thing in a description has no bytes of
  // its own, and no element of the buffer stands where they would be
  EXPECT_TRUE(ty::decode(ty::encoding(ty::var(""))) == ty::var(""));
  EXPECT_TRUE(ty::decode(ty::encoding(ty::var("v"))) == ty::var("v"));
}

TEST(Storage, ReflectDecoderReadsAnyByteButZeroAsARepresentationFollowing) {
  // whether a primitive type has a representation is one byte, and decode in
  // lang/type.C takes any byte but zero to say it has
  ty::bytes enc = ty::encoding(ty::prim("mine", ty::prim("int")));
  const size_t flag = sizeof(uint32_t) + sizeof(size_t) + 4;
  EXPECT_EQ(enc[flag], 1);
  enc[flag] = 2;
  EXPECT_TRUE(ty::decode(enc) == ty::prim("mine", ty::prim("int")));
  EXPECT_TRUE(*hobbes::decode(enc) == *Prim::make("mine", primty("int")));
}

TEST(Storage, ReflectTraversalsShareTheDecodeDepthLimit) {
  // decode refuses a description nested more than maxReflectDecodeDepth deep,
  // and every other function that recurs over one (encode and so ==, show,
  // elimFileRefs, equivModOffset, alignOf, sizeOf) takes the same limit: what
  // decode accepts they all accept, and one level more they all refuse.
  //
  // A description's depth is the number of nodes on its longest path, so
  // nest(n, wrap) is n deep: 'int' inside n-1 wrappers.
  auto nest = [](size_t depth, auto wrap, const char* leaf = "int") {
    ty::desc t = ty::prim(leaf);
    for (size_t i = 1; i < depth; ++i) {
      t = wrap(t);
    }
    return t;
  };
  auto arr  = [](const ty::desc& t) { return ty::array(t); };
  auto farr = [](const ty::desc& t) { return ty::array(t, ty::nat(1)); };

  // the encoding of nest(depth, arr), made without encode so that it can be
  // made for a depth encode refuses
  auto arrBytes = [](size_t depth) {
    ty::bytes bs;
    for (size_t i = 1; i < depth; ++i) {
      ty::w(PRIV_HPPF_TYCTOR_ARR, &bs);
    }
    ty::bytes leaf = ty::encoding(ty::prim("int"));
    bs.insert(bs.end(), leaf.begin(), leaf.end());
    return bs;
  };

  // what a call throws ("" if it returns)
  auto thrown = [](auto f) -> std::string {
    try {
      f();
    } catch (std::exception& ex) {
      return ex.what();
    }
    return "";
  };
  auto startsWith = [](const std::string& s, const std::string& prefix) {
    return s.compare(0, prefix.size(), prefix) == 0;
  };
  const std::string tooDeep = "Type description nesting exceeds the depth limit";

  const size_t limit = ty::maxReflectDecodeDepth;

  // exactly at the limit: accepted by everything
  ty::desc okArr  = nest(limit, arr);
  ty::desc okFArr = nest(limit, farr);
  ty::desc okRec  = ty::record({ ty::Struct::Field("x", -1, nest(limit - 1, farr)) });
  ty::desc okVar  = ty::variant({ ty::Variant::Ctor("x", 0, nest(limit - 1, farr)) });

  EXPECT_TRUE(ty::encoding(okArr) == arrBytes(limit));
  EXPECT_TRUE(ty::decode(arrBytes(limit)) == okArr);
  EXPECT_TRUE(ty::decode(ty::encoding(okFArr)) == okFArr);
  EXPECT_TRUE(okArr != okFArr);
  EXPECT_EQ(ty::show(okArr), std::string(limit - 1, '[') + "int" + std::string(limit - 1, ']'));
  EXPECT_TRUE(ty::elimFileRefs(okArr) == okArr);
  EXPECT_TRUE(ty::elimFileRefs(ty::fileRef(nest(limit - 1, arr))) == nest(limit - 1, arr));
  EXPECT_TRUE(ty::equivModOffset(okArr, nest(limit, arr)));
  EXPECT_TRUE(ty::equivModOffset(okFArr, nest(limit, farr)));
  EXPECT_FALSE(ty::equivModOffset(okArr, nest(limit, arr, "long")));
  EXPECT_EQ(ty::alignOf(okFArr), size_t(4));
  EXPECT_EQ(ty::sizeOf(okFArr), size_t(4));
  EXPECT_EQ(ty::sizeOf(nest(limit, farr, "unit")), size_t(0));
  EXPECT_EQ(ty::alignOf(okRec), size_t(4));
  EXPECT_EQ(ty::sizeOf(okRec), size_t(4));
  EXPECT_EQ(ty::alignOf(okVar), size_t(4));
  EXPECT_EQ(ty::sizeOf(okVar), size_t(8));

  // and where alignOf and sizeOf can't answer at the limit, they say why (and
  // show the type) rather than reporting the limit
  EXPECT_TRUE(startsWith(thrown([&] { ty::alignOf(okArr); }), "Can't determine alignment of variable-length array type: [[["));
  EXPECT_TRUE(startsWith(thrown([&] { ty::sizeOf(okArr); }),  "Can't determine size of variable-length array type: [[["));
  EXPECT_EQ(thrown([&] { ty::sizeOf(nest(limit, farr, "nope")); }), std::string("Can't determine alignment of unknown primitive type: nope"));
  EXPECT_EQ(ty::reflectDecodeDepth, size_t(0));

  // one level past the limit: refused by everything, as too deep
  ty::desc deepArr  = nest(limit + 1, arr);
  ty::desc deepFArr = nest(limit + 1, farr);

  EXPECT_EQ(thrown([&] { ty::decode(arrBytes(limit + 1)); }),      tooDeep);
  EXPECT_EQ(thrown([&] { ty::encoding(deepArr); }),                tooDeep);
  EXPECT_EQ(thrown([&] { (void)(deepArr == deepArr); }),           tooDeep);
  EXPECT_EQ(thrown([&] { (void)(deepArr != okArr); }),             tooDeep);
  EXPECT_EQ(thrown([&] { ty::show(deepArr); }),                    tooDeep);
  EXPECT_EQ(thrown([&] { ty::elimFileRefs(deepArr); }),            tooDeep);
  EXPECT_EQ(thrown([&] { ty::elimFileRefs(ty::fileRef(okArr)); }), tooDeep);
  EXPECT_EQ(thrown([&] { ty::equivModOffset(deepArr, deepArr); }), tooDeep);
  EXPECT_EQ(thrown([&] { ty::alignOf(deepFArr); }),                tooDeep);
  EXPECT_EQ(thrown([&] { ty::sizeOf(deepFArr); }),                 tooDeep);
  EXPECT_EQ(thrown([&] { ty::alignOf(deepArr); }),                 tooDeep);
  EXPECT_EQ(thrown([&] { ty::sizeOf(deepArr); }),                  tooDeep);

  // every level taken was given back, whichever way each call ended
  EXPECT_EQ(ty::reflectDecodeDepth, size_t(0));
  EXPECT_EQ(ty::sizeOf(okFArr), size_t(4));
}

TEST(Storage, CompressedFixedArrayLengthChecksCapacity) {
  auto check = c().compileFn<long(long, long)>("n", "capacity", "ucFixedArrayLength(n, capacity)");
  EXPECT_EQ(check(4, 4), 4L);
  EXPECT_EXCEPTION(check(-1, 4));
  EXPECT_EXCEPTION(check(3, 4));
  EXPECT_EXCEPTION(check(5, 4));
}

static std::string mkFName();

// --- compressed series: counts and lengths taken out of a file are bounded by the bits in the file
//
// the checks are called here as C++ functions (declared in hobbes/db/cbindings.H
// and hobbes/cfregion.H), so every refusal is asserted on every platform and
// no exception has to unwind through compiled code to be seen

// write a compressed series of 'n' longs (7*i) in a single batch
// and return the file offset of that batch
static long writeLongCSeq(const std::string& fname, long n, const std::string& batchSize = "100000") {
  hobbes::cc wc;
  wc.define("cdb", "writeFile(\"" + fname + "\")::(UCModel long sm _)=>(file _ {xs:(cseq long sm " + batchSize + ")})");
  wc.compileFn<void()>("cdb.xs <- initCSeq(cdb)")();
  wc.compileFn<void(long)>("n", "cseqPut(cdb.xs, [7L*i | i <- [0L..n-1L]])")(n);
  return wc.compileFn<long()>("match unroll(load(cdb.xs.t)) with | |1=(b,_)| -> unsafeCast(b)::long | _ -> 0L")();
}

// overwrite a field of the batch at 'batchRef'
template <typename T>
  static void patchBatchField(const std::string& fname, long batchRef, size_t fieldOffset, T value) {
    int fd = open(fname.c_str(), O_WRONLY);
    EXPECT_TRUE(fd >= 0);
    FdCloser closer(fd);
    EXPECT_EQ(pwrite(fd, &value, sizeof(value), batchRef + fieldOffset), static_cast<ssize_t>(sizeof(value)));
  }
template <typename T>
  static T readBatchField(const std::string& fname, long batchRef, size_t fieldOffset) {
    int fd = open(fname.c_str(), O_RDONLY);
    EXPECT_TRUE(fd >= 0);
    FdCloser closer(fd);
    T value = T();
    EXPECT_EQ(pread(fd, &value, sizeof(value), batchRef + fieldOffset), static_cast<ssize_t>(sizeof(value)));
    return value;
  }
static void patchBatchCount(const std::string& fname, long batchRef, uint64_t count) {
  patchBatchField<uint64_t>(fname, batchRef, offsetof(hobbes::fregion::cbatch, count), count);
}

// the series 'xs' of the file that 'rc' has opened as 'cf', as the reader bindings see it
struct CSeqRefs {
  long file;
  long root;
  explicit CSeqRefs(hobbes::cc& rc) :
    file(rc.compileFn<long()>("unsafeCast(cf)::long")()),
    root(rc.compileFn<long()>("unsafeCast(cf.xs)::long")()) {
  }
};
struct UCReaderOn {
  hobbes::UCReader* r;
  explicit UCReaderOn(const CSeqRefs& s) : r(hobbes::makeUCReader(s.file, s.root, 100000)) { }
  ~UCReaderOn() { hobbes::destroyUCReader(r); }
  UCReaderOn(const UCReaderOn&) = delete;
  UCReaderOn& operator=(const UCReaderOn&) = delete;
};

// the first batch of a compressed series, found as fregion::crseries finds it
static uint64_t firstCBatchRef(hobbes::fregion::imagefile* f, const std::string& series) {
  using namespace hobbes::fregion;
  auto b = f->bindings.find(series);
  EXPECT_TRUE(b != f->bindings.end());
  uint64_t root = *reinterpret_cast<uint64_t*>(mapFileDataInFile(f, b->second.offset, sizeof(uint64_t), "test series root"));
  auto* node = reinterpret_cast<uint64_t*>(mapFileDataInFile(f, root, 3*sizeof(uint64_t), "test series node"));
  EXPECT_EQ(node[0], uint64_t(1));
  return node[1];
}
static uint64_t firstCBatchRef(const std::string& fname, const std::string& series) {
  using namespace hobbes::fregion;
  imagefile* f = openFile(fname, true);
  uint64_t r = 0;
  try {
    r = firstCBatchRef(f, series);
  } catch (...) {
    closeFile(f);
    throw;
  }
  closeFile(f);
  return r;
}

static const long oneSegmentOfBits = static_cast<long>(hobbes::fregion::csegm::maxBits + hobbes::fregion::arithn::cbits);

TEST(Storage, CompressedArrayLengthsAreBoundedByTheirBatch) {
  std::string fname = mkFName();
  try {
    long batchRef = writeLongCSeq(fname, 64);

    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    CSeqRefs xs(rc);

    {
      UCReaderOn r(xs);
      long bits = static_cast<long>(hobbes::ucReaderBitsLeft(r.r));
      EXPECT_TRUE(bits >= 64*8 && bits <= 64*64);

      // a length that the batch could hold is fine, even one past the old fixed limit of a million
      // (a symbol can take much less than a bit, so a long array of one repeated value is small)
      EXPECT_EQ(hobbes::checkedUCArrayLength(r.r, 0), 0L);
      EXPECT_EQ(hobbes::checkedUCArrayLength(r.r, 10), 10L);
      EXPECT_EQ(hobbes::checkedUCArrayLength(r.r, 1000001), 1000001L);
      long most = (bits + 1) * 49152L;
      EXPECT_EQ(hobbes::checkedUCArrayLength(r.r, most), most);

      // but not a negative one, or more than the bits left in the batch could code
      EXPECT_EXCEPTION(hobbes::checkedUCArrayLength(r.r, -1));
      EXPECT_EXCEPTION(hobbes::checkedUCArrayLength(r.r, std::numeric_limits<long>::min()));
      EXPECT_EXCEPTION(hobbes::checkedUCArrayLength(r.r, most + 1));
      EXPECT_EXCEPTION(hobbes::checkedUCArrayLength(r.r, 1L << 40));
      EXPECT_EXCEPTION(hobbes::checkedUCArrayLength(r.r, std::numeric_limits<long>::max()));

      // and room is made up front for no more elements than there are bits to decode them from
      EXPECT_EQ(hobbes::ucArrayCapacity(r.r, -1), 0L);
      EXPECT_EQ(hobbes::ucArrayCapacity(r.r, 0), 0L);
      EXPECT_EQ(hobbes::ucArrayCapacity(r.r, 10), 10L);
      EXPECT_EQ(hobbes::ucArrayCapacity(r.r, most), bits + 1);
    }

    // with no bits left, an array can still be as long as the old fixed limit
    // (elements of a type with one value take no bits, however many there are)
    // but room is made for its elements only as they are decoded
    patchBatchField<uint32_t>(fname, batchRef, offsetof(hobbes::fregion::cbatch, bitIndex), 0);
    {
      UCReaderOn r(xs);
      EXPECT_EQ(hobbes::ucReaderBitsLeft(r.r), size_t(0));
      EXPECT_EQ(hobbes::checkedUCArrayLength(r.r, 1000000), 1000000L);
      EXPECT_EXCEPTION(hobbes::checkedUCArrayLength(r.r, 1000001));
      EXPECT_EQ(hobbes::ucArrayCapacity(r.r, 1000000), 1L);
    }

    // neither the stored write position nor the stored roll can claim bits that the file doesn't have
    patchBatchField<uint32_t>(fname, batchRef, offsetof(hobbes::fregion::cbatch, bitIndex), 0xFFFFFFFFU);
    patchBatchField<uint32_t>(fname, batchRef, offsetof(hobbes::fregion::cbatch, roll), 0xFFFFFFFFU);
    {
      UCReaderOn r(xs);
      EXPECT_EQ(static_cast<long>(hobbes::ucReaderBitsLeft(r.r)), oneSegmentOfBits - 16);
      EXPECT_EQ(hobbes::ucArrayCapacity(r.r, 1L << 40), oneSegmentOfBits - 16 + 1);
      EXPECT_EXCEPTION(hobbes::checkedUCArrayLength(r.r, 1L << 40));
    }

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedArrayLengthsFollowAnAppendingWriter) {
  std::string fname = mkFName();
  try {
    hobbes::cc wc;
    wc.define("cdb", "writeFile(\"" + fname + "\")::(UCModel long sm _)=>(file _ {xs:(cseq long sm 100000)})");
    wc.compileFn<void()>("cdb.xs <- initCSeq(cdb)")();
    wc.compileFn<void()>("cseqPut(cdb.xs, [0L])")();

    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    CSeqRefs xs(rc);
    UCReaderOn r(xs);

    // the reader works out how many bits its batch has, and what can't be decoded out of them
    EXPECT_FALSE(hobbes::ucReaderEOF(r.r));
    long bits = static_cast<long>(hobbes::ucReaderBitsLeft(r.r));
    long n    = (bits + 1) * 49152L + 1;
    EXPECT_TRUE(n > 1000000);
    EXPECT_EXCEPTION(hobbes::checkedUCArrayLength(r.r, n));

    // then a writer adds to the batch: the reader has to notice before it refuses a length
    wc.compileFn<void()>("cseqPut(cdb.xs, [7L*i | i <- [1L..64L]])")();
    EXPECT_EQ(hobbes::checkedUCArrayLength(r.r, n), n);
    EXPECT_TRUE(static_cast<long>(hobbes::ucReaderBitsLeft(r.r)) > bits);

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedArraysAppendedWhileReadAreRead) {
  std::string fname = mkFName();
  try {
    // as above, but through the compiled reader: it has measured its batch
    // when a writer appends an array that only the new bits could hold
    hobbes::cc c;
    c.define("cdb", "writeFile(\"" + fname + "\")::(UCModel [byte] sm _)=>(file _ {xs:(cseq [byte] sm 100)})");
    c.compileFn<void()>("cdb.xs <- initCSeq(cdb)")();
    c.compileFn<void()>("cseqPut(cdb.xs, [[0X01]])")();
    c.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");

    EXPECT_EQ(c.compileFn<long()>(
      "do {"
      "  r  = ucReaderMake(unsafeCast(cf), unsafeCast(cf.xs), 100L);"
      "  dm = (ucAllocModel::(UCModel [byte] _ _)=>_)(unsafeCast(cf), true);"
      "  (ucPrepModelTop::(UCModelTop [byte] _ _)=>(_,_)->())(r, dm);"
      "  e0 = ucReaderEOF(r);"
      "  cseqPut(cdb.xs, [[0X00 | _ <- [1L..1100000L]]]);"
      "  x  = (ucRead::(UCRead [byte] _ _)=>(_,_)->[byte])(r, dm);"
      "  y  = (ucRead::(UCRead [byte] _ _)=>(_,_)->[byte])(r, dm);"
      "  (ucDeallocModel::(UCModel [byte] _ _)=>_->())(dm);"
      "  ucReaderDestroy(r);"
      "  return if (e0) then -1L else (size(x) + size(y))"
      "}")(), 1100001L);

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedArraysLargerThanTheirBitsRoundTrip) {
  std::string fname = mkFName();
  try {
    // three million repeated bytes compress to far fewer bits than there are
    // bytes, so the decoder has to grow the array as it reads it
    {
      hobbes::cc wc;
      wc.define("cdb", "writeFile(\"" + fname + "\")::(UCModel [byte] sm _)=>(file _ {xs:(cseq [byte] sm 100)})");
      wc.compileFn<void()>("cdb.xs <- initCSeq(cdb)")();
      wc.compileFn<void()>("cseqPut(cdb.xs, [[], [0X01, 0X02, 0X03], [0X00 | _ <- [0L..2999999L]], [0X04]])")();
    }

    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_EQ(rc.compileFn<long()>("size(cf.xs)")(), 4L);
    EXPECT_TRUE(rc.compileFn<bool()>("[size(x) | x <- cf.xs[0:size(cf.xs)]] == [0L, 3L, 3000000L, 1L]")());
    EXPECT_EQ(rc.compileFn<long()>("let ys = cf.xs[0:4L][2] in size([b | b <- ys, not(b == 0X00)])")(), 0L);
    EXPECT_TRUE(rc.compileFn<bool()>("let xs = cf.xs[0:4L] in xs[1] == [0X01, 0X02, 0X03] and xs[3] == [0X04]")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedArraysOfValuesThatTakeNoBitsAreRead) {
  std::string fname = mkFName();
  try {
    // an array of units, or of an enumeration with one name, is coded as its
    // length alone: there are no bits behind its elements to bound them by
    {
      hobbes::cc wc;
      wc.define("cdb", "writeFile(\"" + fname + "\")::(UCModel [()] usm _, UCModel [|only|] esm _)=>(file _ {us:(cseq [()] usm 100), es:(cseq [|only|] esm 100)})");
      wc.compileFn<void()>("do { cdb.us <- initCSeq(cdb); cdb.es <- initCSeq(cdb); }")();
      wc.compileFn<void()>("cseqPut(cdb.us, [[() | _ <- [1L..60000L]], [], [() | _ <- [1L..1000000L]]])")();
      wc.compileFn<void()>("cseqPut(cdb.es, [[|only| | _ <- [1L..60000L]], [], [|only| | _ <- [1L..1000000L]]])")();
    }

    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_TRUE(rc.compileFn<bool()>("[size(x) | x <- cf.us[0:]] == [60000L, 0L, 1000000L]")());
    EXPECT_TRUE(rc.compileFn<bool()>("[size(x) | x <- cf.es[0:]] == [60000L, 0L, 1000000L]")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedSeriesRejectsStoredCountsPastTheFile) {
  std::string fname = mkFName();
  try {
    long batchRef = writeLongCSeq(fname, 64);
    EXPECT_TRUE(batchRef > 0);

    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    CSeqRefs xs(rc);
    EXPECT_EQ(hobbes::checkedUCSeqLength(xs.file, xs.root), 64L);
    EXPECT_EQ(rc.compileFn<long()>("size(cf.xs)")(), 64L);

    // a count past what the whole file could code is refused before it's
    // summed into a length, or used to size the array of every value
    struct stat sb;
    EXPECT_EQ(stat(fname.c_str(), &sb), 0);
    uint64_t fileBits = 8 * static_cast<uint64_t>(sb.st_size);

    for (uint64_t badCount : {(fileBits + 64) * 49152, uint64_t(1) << 50, uint64_t(1) << 63, ~uint64_t(0)}) {
      patchBatchCount(fname, batchRef, badCount);
      EXPECT_EXCEPTION(hobbes::checkedUCSeqLength(xs.file, xs.root));
    }

    // a count that the file could hold is not refused, whatever the batch size says
    // (reading it stops at the bits in the batch, see CompressedSeriesStopsAtTheEndOfItsBits)
    for (uint64_t count : {uint64_t(0), uint64_t(63), uint64_t(100001), fileBits * 49152}) {
      patchBatchCount(fname, batchRef, count);
      EXPECT_EQ(hobbes::checkedUCSeqLength(xs.file, xs.root), static_cast<long>(count));
    }

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedSeriesTotalsAreBoundedByTheFile) {
  std::string fname = mkFName();
  try {
    // three batches, each with a count that the file could hold by itself
    {
      hobbes::cc wc;
      wc.define("cdb", "writeFile(\"" + fname + "\")::(UCModel long sm _)=>(file _ {xs:(cseq long sm 10)})");
      wc.compileFn<void()>("cdb.xs <- initCSeq(cdb)")();
      wc.compileFn<void()>("cseqPut(cdb.xs, [7L*i | i <- [0L..24L]])")();
    }

    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    CSeqRefs xs(rc);
    EXPECT_EQ(hobbes::checkedUCSeqLength(xs.file, xs.root), 25L);

    struct stat sb;
    EXPECT_EQ(stat(fname.c_str(), &sb), 0);
    uint64_t most = 8 * static_cast<uint64_t>(sb.st_size) * 49152;

    auto batchRefs = rc.compileFn<const hobbes::array<long>*()>("toArray(flMap(\\b.unsafeCast(b)::long, cf.xs.t))")();
    EXPECT_EQ(batchRefs->size, size_t(3));
    for (size_t i = 0; i < batchRefs->size; ++i) {
      patchBatchCount(fname, batchRefs->data[i], (2 * most) / 3);
    }
    EXPECT_EXCEPTION(hobbes::checkedUCSeqLength(xs.file, xs.root));

    for (size_t i = 0; i < batchRefs->size; ++i) {
      patchBatchCount(fname, batchRefs->data[i], most / 3);
    }
    EXPECT_EQ(hobbes::checkedUCSeqLength(xs.file, xs.root), static_cast<long>(3 * (most / 3)));

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedSeriesStopsAtTheEndOfItsBits) {
  std::string fname = mkFName();
  try {
    // a count that passes the bounds but claims far more values than the batch has bits for
    long batchRef = writeLongCSeq(fname, 64, "100000000");
    patchBatchCount(fname, batchRef, 5000000);

    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    CSeqRefs xs(rc);
    EXPECT_EQ(hobbes::checkedUCSeqLength(xs.file, xs.root), 5000000L);
    EXPECT_EQ(rc.compileFn<long()>("size(cf.xs)")(), 5000000L);

    auto readAll   = rc.compileFn<long()>("size(cf.xs[0:5000000L])");
    auto readFirst = rc.compileFn<bool()>("cf.xs[0:64L] == [7L*i | i <- [0L..63L]]");

    // alone, and then with a stored roll and a stored write position that claim more bits too
    uint32_t bitIndex = readBatchField<uint32_t>(fname, batchRef, offsetof(hobbes::fregion::cbatch, bitIndex));
    EXPECT_EQ(bitIndex, uint32_t(64*64));
    struct Claim { uint32_t roll; uint32_t bitIndex; long most; };
    for (const Claim& claim : {Claim{0, bitIndex, 80}, Claim{1, bitIndex, 80}, Claim{0xFFFFFFFFU, bitIndex, 80}, Claim{0xFFFFFFFFU, 0xFFFFFFFFU, 600}}) {
      patchBatchField<uint32_t>(fname, batchRef, offsetof(hobbes::fregion::cbatch, roll), claim.roll);
      patchBatchField<uint32_t>(fname, batchRef, offsetof(hobbes::fregion::cbatch, bitIndex), claim.bitIndex);

      // reading stops once the decoder runs out of the bits in the batch
      // (not millions of values decoded out of zeroes),
      // and the 64 values that were written read back as they were
      long n = readAll();
      EXPECT_TRUE(n >= 64 && n <= claim.most);
      EXPECT_TRUE(readFirst());

      // and room is made for no more values than the batch has bits
      UCReaderOn r(xs);
      EXPECT_TRUE(hobbes::ucArrayCapacity(r.r, 5000000) <= oneSegmentOfBits);
    }

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

DEFINE_ENUM(
  CThird,
  (Low),
  (Mid),
  (High)
);

TEST(Storage, CompressedSeriesReadValuesWhoseBitsAreOwed) {
  using namespace hobbes::fregion;

  std::string fname = mkFName();
  try {
    // always write the value whose third of the encoder's range holds the midpoint of the
    // code space: the encoder then never has a bit that it can put, and only adds to the bits that it owes
    std::vector<int> tags;
    long batchRef = 0;
    {
      cwriter w(fname);
      auto& xs = w.series<CThird>("xs", 1000);
      batchRef = static_cast<long>(firstCBatchRef(xs.file(), "xs"));
      for (int i = 0; i < 100; ++i) {
        auto low   = readBatchField<arithn::code>(fname, batchRef, offsetof(cbatch, low));
        auto range = readBatchField<arithn::code>(fname, batchRef, offsetof(cbatch, high)) - low + 1;
        tags.push_back((low + range/3 > arithn::chalf) ? 0 : (low + 2*range/3 > arithn::chalf) ? 1 : 2);
        xs(CThird(static_cast<CThird::Enum>(tags.back())));
      }
    }
    EXPECT_EQ(readBatchField<uint32_t>(fname, batchRef, offsetof(cbatch, bitIndex)), uint32_t(0));
    EXPECT_TRUE(readBatchField<uint32_t>(fname, batchRef, offsetof(cbatch, roll)) > 100);

    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    rc.define("tagOf", "\\x.match x with | |Low| -> 0 | |Mid| -> 1 | |High| -> 2");
    EXPECT_EQ(rc.compileFn<long()>("size(cf.xs)")(), 100L);
    EXPECT_EQ(rc.compileFn<long()>("size(cf.xs[0:])")(), 100L);
    EXPECT_TRUE(rc.compileFn<bool()>("[x == y | (x,y) <- zip(cf.xs, cf.xs[0:])] == repeat(true, 100L)")());

    auto lookup = rc.compileFn<int(long)>("i", "match elementM(cf.xs, i) with | |1=x| -> tagOf(x) | _ -> -1");
    creader r(fname);
    auto& xs = r.series<CThird>("xs");
    CThird x;
    for (size_t i = 0; i < tags.size(); ++i) {
      EXPECT_EQ(lookup(static_cast<long>(i)), tags[i]);
      EXPECT_TRUE(xs.next(&x));
      EXPECT_EQ(static_cast<int>(x.value), tags[i]);
    }
    EXPECT_EQ(lookup(100), -1);
    EXPECT_FALSE(xs.next(&x));

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedSeriesHaveNoElementPastTheirBits) {
  std::string fname = mkFName();
  try {
    // a batch whose count is far more than the values that its bits can hold
    long batchRef = writeLongCSeq(fname, 64);
    patchBatchCount(fname, batchRef, 1000);

    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_EQ(rc.compileFn<long()>("size(cf.xs)")(), 1000L);

    // there is no value under the size where the bits have run out, none after the last batch, and none before index 0
    auto lookup = rc.compileFn<long(long)>("i", "match elementM(cf.xs, i) with | |1=x| -> x | _ -> -1L");
    EXPECT_EQ(lookup(0), 0L);
    EXPECT_EQ(lookup(63), 7L*63);
    EXPECT_EQ(lookup(999), -1L);
    EXPECT_EQ(lookup(200000), -1L);
    EXPECT_EQ(lookup(-1), -1L);

    auto at = rc.compileFn<long(long)>("i", "element(cf.xs, i)");
    EXPECT_EQ(at(63), 7L*63);
#if !defined(__APPLE__)
    // (compiled code can't be unwound by an exception on macOS)
    EXPECT_EXCEPTION_MSG(at(999), std::exception, "no value to read at index 999");
    EXPECT_EXCEPTION(at(-1));
    EXPECT_EXCEPTION(rc.compileFn<void()>("each(\\_.(), cf.xs)")());
#endif

    // and none in a batch that has bits but counts no values
    patchBatchCount(fname, batchRef, 0);
    EXPECT_EQ(lookup(0), -1L);

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedSeriesWithNoBatchHaveNoElements) {
  std::string fname = mkFName();
  try {
    hobbes::cc c;
    c.define("cdb", "writeFile(\"" + fname + "\")::(UCModel long sm _)=>(file _ {xs:(cseq long sm 10)})");
    EXPECT_EQ(c.compileFn<long()>("size(cdb.xs[0:])")(), 0L);
    EXPECT_TRUE(c.compileFn<bool()>("isNothing(elementM(cdb.xs, 0L))")());
    EXPECT_TRUE(c.compileFn<bool()>("do { captureStdout(); print(cdb.xs); return (releaseStdout() == \"[]\") }")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedSeriesPrintAsCSVUpToTheEndOfTheirBits) {
  std::string fname = mkFName();
  try {
    {
      hobbes::cc wc;
      wc.define("cdb", "writeFile(\"" + fname + "\")::(UCModel {x:long} sm _)=>(file _ {xs:(cseq {x:long} sm 100000)})");
      wc.compileFn<void()>("cdb.xs <- initCSeq(cdb)")();
      wc.compileFn<void()>("cseqPut(cdb.xs, [{x=7L*i} | i <- [0L..63L]])")();
    }
    patchBatchCount(fname, static_cast<long>(firstCBatchRef(fname, "xs")), 100000);

    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    long n = rc.compileFn<long()>("size(cf.xs[0:])")();
    EXPECT_TRUE(n >= 64 && n <= 80);

    // one line for the header, and one more for every value that there were bits to read
    std::string csv = makeStdString(rc.compileFn<const hobbes::array<char>*()>("do { captureStdout(); printCSV(cf.xs); return releaseStdout() }")());
    EXPECT_EQ(static_cast<long>(std::count(csv.begin(), csv.end(), '\n')), n+1);

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedSeriesBatchesCanHoldOneValueMoreThanTheirSize) {
  std::string fname = mkFName();
  try {
    // a writer counts a value before it starts the next batch, so one that is
    // stopped in between leaves a batch at its full size, and the writer that
    // resumes it adds a value before it starts the next batch: 101 values in
    // a batch of a series declared with batches of 100 (made here by writing
    // the first batch with a writer told that the batch size is 101)
    {
      hobbes::cc wc;
      wc.define("cdb", "writeFile(\"" + fname + "\")::(UCModel long sm _)=>(file _ {xs:(cseq long sm 100)})");
      wc.compileFn<void()>("cdb.xs <- initCSeq(cdb)")();
      wc.compileFn<void()>(
        "do {"
        "  w  = ucWriterMake(unsafeCast(cdb), unsafeCast(cdb.xs), 101L, sizeOf::(SizeOf (pcsmodel 8) _)=>_);"
        "  dm = (ucAllocModel::(UCModel long _ _)=>_)(unsafeCast(cdb), false);"
        "  (ucPrepModel::(UCModel long (pcsmodel 8) _)=>_)(unsafeCast(ucWriterModelData(w))::(pcsmodel 8), dm);"
        "  ucRootPutN(w, dm, [7L*i | i <- [0L..100L]], 0L);"
        "  (ucDeallocModel::(UCModel long _ _)=>_->())(dm);"
        "  ucWriterDestroy(w);"
        "}")();
      wc.compileFn<void()>("cseqPut(cdb.xs, [7L*i | i <- [101L..149L]])")();
    }

    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_TRUE(rc.compileFn<bool()>("[load(b).count | b <- toArray(flMap(id, cf.xs.t))] == [101L, 49L]")());

    CSeqRefs xs(rc);
    EXPECT_EQ(hobbes::checkedUCSeqLength(xs.file, xs.root), 150L);
    EXPECT_EQ(rc.compileFn<long()>("size(cf.xs)")(), 150L);
    EXPECT_TRUE(rc.compileFn<bool()>("cf.xs[0:] == [7L*i | i <- [0L..149L]]")());
    EXPECT_TRUE(rc.compileFn<bool()>("[x | x <- cf.xs] == [7L*i | i <- [0L..149L]]")());

    // and a lookup by index finds each value where it is
    EXPECT_TRUE(rc.compileFn<bool()>("cf.xs[100:] == [7L*i | i <- [100L..149L]]")());
    EXPECT_TRUE(rc.compileFn<bool()>("[element(cf.xs, i) | i <- [0L..149L]] == [7L*i | i <- [0L..149L]]")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedSeriesWithABatchSizeOfZeroAreRead) {
  // a writer puts one value in each batch of a series declared with a batch size of 0
  EXPECT_EQ(hobbes::checkedUCBatchSize(0), 1L);
  EXPECT_EQ(hobbes::checkedUCBatchSize(-3), 1L);
  EXPECT_EQ(hobbes::checkedUCBatchSize(1), 1L);
  EXPECT_EQ(hobbes::checkedUCBatchSize(100000), 100000L);

  std::string fname = mkFName();
  try {
    {
      hobbes::fregion::cwriter w(fname);
      auto& xs = w.series<int>("xs", 0);
      for (int i = 0; i < 5; ++i) {
        xs(7*i);
      }
    }

    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_EQ(rc.compileFn<long()>("size(cf.xs)")(), 5L);
    EXPECT_TRUE(rc.compileFn<bool()>("cf.xs[0:] == [0, 7, 14, 21, 28]")());
    EXPECT_TRUE(rc.compileFn<bool()>("cf.xs[2:4] == [14, 21]")());
    EXPECT_TRUE(rc.compileFn<bool()>("cf.xs[4:5] == [28]")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedFixedArraysNeverTakePastTheirLength) {
  std::string fname = mkFName();
  try {
    writeLongCSeq(fname, 64);

    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");

    // asked for far more elements than a [:long|4:] holds, only 4 are decoded
    // (and so the value after them is the one read next)
    EXPECT_TRUE(rc.compileFn<bool()>(
      "do {"
      "  r  = ucReaderMake(unsafeCast(cf), unsafeCast(cf.xs), 100000L);"
      "  dm = (ucAllocModel::(UCModel long _ _)=>_)(unsafeCast(cf), true);"
      "  (ucPrepModelTop::(UCModelTop long _ _)=>(_,_)->())(r, dm);"
      "  x  = ucFTakeNStep(r, dm, 1000L, newPrim()::[:long|4:], 0L);"
      "  y  = (ucRead::(UCRead long _ _)=>(_,_)->long)(r, dm);"
      "  (ucDeallocModel::(UCModel long _ _)=>_->())(dm);"
      "  ucReaderDestroy(r);"
      "  return (saelem(x,0L) == 0L and saelem(x,1L) == 7L and saelem(x,2L) == 14L and saelem(x,3L) == 21L and y == 28L)"
      "}")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedFixedArraysAreDecodedWhole) {
  std::string fname = mkFName();
  try {
    // a batch whose bits end part of the way through its first element
    long batchRef = writeLongCSeq(fname, 64);
    patchBatchField<uint32_t>(fname, batchRef, offsetof(hobbes::fregion::cbatch, bitIndex), 0);

    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");

    // every element is decoded over what its memory held before
    EXPECT_TRUE(rc.compileFn<bool()>(
      "do {"
      "  r  = ucReaderMake(unsafeCast(cf), unsafeCast(cf.xs), 100000L);"
      "  dm = (ucAllocModel::(UCModel long _ _)=>_)(unsafeCast(cf), true);"
      "  (ucPrepModelTop::(UCModelTop long _ _)=>(_,_)->())(r, dm);"
      "  x  = ucFTakeNStep(r, dm, 4L, [-1L | _ <- newPrim()::[:long|4:]], 0L);"
      "  e  = ucReaderEOF(r);"
      "  (ucDeallocModel::(UCModel long _ _)=>_->())(dm);"
      "  ucReaderDestroy(r);"
      "  return (e and not(-1L in x[0:]))"
      "}")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// the same bounds in the C++ reader (fregion::creader)
TEST(Storage, CFRegionSeriesStopAtTheEndOfTheirBits) {
  std::string fname = mkFName();
  try {
    {
      hobbes::fregion::cwriter w(fname);
      auto& xs = w.series<int>("xs", 100000000);
      for (int i = 0; i < 64; ++i) {
        xs(7*i);
      }
    }

    // a batch that claims millions of values, and bits that it doesn't have
    long batchRef = static_cast<long>(firstCBatchRef(fname, "xs"));
    patchBatchCount(fname, batchRef, 5000000);
    patchBatchField<uint32_t>(fname, batchRef, offsetof(hobbes::fregion::cbatch, roll), 0xFFFFFFFFU);

    hobbes::fregion::creader r(fname);
    auto& xs = r.series<int>("xs");
    long n = 0;
    int  x = 0;
    while (n < 1000000 && xs.next(&x)) {
      if (n < 64) {
        EXPECT_EQ(x, static_cast<int>(7*n));
      }
      ++n;
    }
    EXPECT_TRUE(n >= 64 && n <= 80);
    EXPECT_FALSE(xs.next(&x));

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CFRegionSequenceLengthsAreBoundedByTheirBatch) {
  using namespace hobbes::fregion;
  using CStr = compress<std::string>;

  // a string is coded as its length and then its characters, so a series of
  // lengths is the start of a series of strings that have no characters
  for (uint64_t len : {uint64_t(900000), uint64_t(1) << 40, ~uint64_t(0)}) {
    std::string fname = mkFName();
    imagefile* f = nullptr;
    try {
      {
        cwriter w(fname);
        w.series<uint64_t>("xs", 1000)(len);
      }

      f = openFile(fname, true);
      const auto* batch = reinterpret_cast<const cbatch*>(mapFileDataInFile(f, firstCBatchRef(f, "xs"), sizeof(cbatch), "test batch"));

      crbitstream bits(f);
      bits.reset(batch);

      std::unique_ptr<CStr::PModel> pm(new CStr::PModel);
      std::unique_ptr<CStr::CModel> cm(new CStr::CModel);
      memset(reinterpret_cast<void*>(pm.get()), 0, sizeof(CStr::PModel));
      CStr::init(*pm, cm.get());

      std::string s = "unread";
      if (len <= crbitstream::maxUnboundedArrayLength) {
        // a length that may be read is read only as far as there are bits for its characters,
        // and room is only made for the characters that are read
        CStr::read(&bits, pm.get(), cm.get(), &s);
        EXPECT_TRUE(s.size() < 64);
        EXPECT_TRUE(s.capacity() < 4096);
      } else {
        // a length that the batch could not hold is refused before anything is made room for
        EXPECT_EXCEPTION(CStr::read(&bits, pm.get(), cm.get(), &s));
        EXPECT_EQ(s, std::string("unread"));
      }

      closeFile(f);
      unlink(fname.c_str());
    } catch (...) {
      if (f != nullptr) {
        closeFile(f);
      }
      unlink(fname.c_str());
      throw;
    }
  }
}

TEST(Storage, CFRegionSequencesLargerThanTheirBitsRoundTrip) {
  std::string fname = mkFName();
  try {
    // repeated characters compress to fewer bits than there are characters,
    // so the reader has to make more room for a string as it reads it
    std::vector<std::string> strs = {"", "abc", std::string(300000, 'x'), "z", std::string(70000, '\0')};
    std::vector<std::vector<int>> vecs = {{}, {1, 2, 3}, std::vector<int>(200000, 42), {4}};
    {
      hobbes::fregion::cwriter w(fname);
      auto& ss = w.series<std::string>("strs", 100);
      for (const auto& s : strs) {
        ss(s);
      }
      auto& vs = w.series<std::vector<int>>("vecs", 100);
      for (const auto& v : vecs) {
        vs(v);
      }
    }

    hobbes::fregion::creader r(fname);
    auto& ss = r.series<std::string>("strs");
    for (const auto& s : strs) {
      std::string x;
      EXPECT_TRUE(ss.next(&x));
      EXPECT_TRUE(x == s);
    }
    std::string noStr;
    EXPECT_FALSE(ss.next(&noStr));

    auto& vs = r.series<std::vector<int>>("vecs");
    for (const auto& v : vecs) {
      std::vector<int> x;
      EXPECT_TRUE(vs.next(&x));
      EXPECT_TRUE(x == v);
    }
    std::vector<int> noVec;
    EXPECT_FALSE(vs.next(&noVec));

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

template <typename T>
  T sum(const T* b, const T* e) {
    T r = T(0);
    while (b != e) {
      r += *b;
      ++b;
    }
    return r;
  }

template <typename T>
  T sum(const array<T>* vs) {
    return sum<T>(vs->data, vs->data + vs->size);
  }

template <typename T>
  void initSeq(array<T>* vs, size_t k, T i, T e) {
    while (i != e) {
      vs->data[k++] = i;
      ++i;
    }
    vs->size = k;
  }

template <typename T>
  T sumFromTo(T s, T e) {
    T n = e - s;
    return ((n*(n+1))/2) - ((s*(s+1))/2);
  }

static bool fileExists(const char* fileName) {
  FILE* fd = fopen(fileName, "r");
  if (fd != nullptr) {
    fclose(fd);
    return true;
  } else {
    return false;
  }
}

static std::string mkFName() {
  return uniqueFilename("/tmp/hdb-unittest", ".db");
}

// A file reference carries the expression of its file, which is evaluated again at global scope wherever the
// reference is used. Where the file was reached through a local variable (of the name of the global one: nothing
// else can be found again at global scope), that expression is the variable as it was written.
TEST(Storage, FileReferencesThroughALocalVariableOfTheFilesName) {
  std::string fname = mkFName();
  try {
    hobbes::cc wc;
    wc.define("cdb", "writeFile(\"" + fname + "\")::(file _ {vs:[int]@?})");
    wc.compileFn<void()>("cdb.vs <- allocateArray(10L)")();
    compile(&wc, wc.readModule("sizeThroughArg cdb = size(load(cdb.vs))"));
    EXPECT_EQ(wc.compileFn<long()>("sizeThroughArg(cdb)")(), 10L);
    EXPECT_EQ(wc.compileFn<long()>("case (|A=cdb|) of |A:cdb = size(load(cdb.vs))|")(), 10L);
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, uniqueFilenames) {
  // Create file1
  std::string file1 = uniqueFilename("/tmp/hfiles-unittest", ".log.staging");
  EXPECT_TRUE(fileExists(file1.c_str()));

  // Create file2
  std::string file2;
  try {
    file2 = uniqueFilename("/tmp/hfiles-unittest", ".log.staging");
  }
  catch(...) {
    unlink(file1.c_str());
    throw;
  }
  EXPECT_TRUE(fileExists(file2.c_str()));

  // Rename file2 to file 3
  std::string file3;
  try{
    file3 = moveToUniqueFilename(file2, "/tmp/hfiles-unittest", ".log");
  }
  catch(...) {
    unlink(file2.c_str());
    unlink(file1.c_str());
    throw;
  }
  EXPECT_FALSE(fileExists(file2.c_str()));
  EXPECT_TRUE(fileExists(file3.c_str()));

  // Clean up the files
  unlink(file3.c_str());
  unlink(file1.c_str());
}

TEST(Storage, FileHasOneWriterAtATime) {
  // To append a session to an existing log file, hog opens a writer on each
  // candidate file to look at its structure -- the files that its other
  // sessions are writing among them. A series keeps its write position to
  // itself and only the record count in the file, so a second writer on a file
  // in use stores over the first one's records and, never seeing the batch
  // fill up, past the end of it. lockForWriting is what tells a file in use
  // from a free one.
  std::string fname = mkFName();
  try {
    std::unique_ptr<writer> w0(new writer(fname));
    EXPECT_TRUE(lockForWriting(w0.get()));
    EXPECT_TRUE(lockForWriting(w0.get())); // the writer that has the file can ask again

    // a second writer on the file can't take it, though the same process opened it
    std::unique_ptr<writer> w1(new writer(fname));
    EXPECT_FALSE(lockForWriting(w1.get()));

    // and closing that writer doesn't give up the file on behalf of the first
    w1.reset();
    w1.reset(new writer(fname));
    EXPECT_FALSE(lockForWriting(w1.get()));

    // the file is free once the writer that took it is gone
    w0.reset();
    EXPECT_TRUE(lockForWriting(w1.get()));

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

static std::string fileBytes(const std::string& path) {
  std::ifstream in(path, std::ios::binary);
  return std::string(std::istreambuf_iterator<char>(in), std::istreambuf_iterator<char>());
}

// what a script's writeFile runs (db/bindings.C), called here as a script
// calls it but from C++: on macOS an exception can't be thrown through
// compiled code, so a writeFile that is refused there ends the process
// instead of reaching a test's catch
namespace hobbes { long writeFileRT(const array<char>*, long); }

static MonoTypePtr fileStructure(const std::string& field, const MonoTypePtr& ty) {
  return MonoTypePtr(Record::make(Record::Members{Record::Member(field, ty)}));
}

// (the writer this returns is the one writeFile keeps for the life of the
//  process, and is not to be deleted)
static writer* writeFileAs(const std::string& path, const MonoTypePtr& structure) {
  return reinterpret_cast<writer*>(writeFileRT(makeString(path), reinterpret_cast<long>(is<Record>(structure))));
}

// removes a test's files on every way out of it, including a failed EXPECT
struct FileRemover {
  std::vector<std::string> paths;
  ~FileRemover() {
    for (const auto& path : paths) {
      unlink(path.c_str());
    }
  }
  const std::string& add(const std::string& path) {
    paths.push_back(path);
    return paths.back();
  }
};

// how many of this process's descriptors are open on a file
static size_t descriptorsOn(const std::string& path) {
  struct stat want;
  if (::stat(path.c_str(), &want) != 0) {
    return 0;
  }
  struct rlimit lim;
  long          maxfd = (::getrlimit(RLIMIT_NOFILE, &lim) == 0 && lim.rlim_cur != RLIM_INFINITY) ? static_cast<long>(lim.rlim_cur) : 65536;
  size_t        n     = 0;
  for (long fd = 0; fd < std::min<long>(maxfd, 65536); ++fd) {
    struct stat sb;
    if (::fstat(static_cast<int>(fd), &sb) == 0 && sb.st_dev == want.st_dev && sb.st_ino == want.st_ino) {
      ++n;
    }
  }
  return n;
}

TEST(Storage, WriteFileTakesTheFile) {
  // writeFile gets a writer of its own on the file, so it must take the file
  // (as hog sessions do, see FileHasOneWriterAtATime) or it stores over the
  // data of a writer that already has it
  const std::string inUse = "file is open for writing by another process";
  const MonoTypePtr xInt  = fileStructure("x", primty("int"));
  FileRemover       files;

  // a file another writer has is refused, and left as it was
  {
    std::string fname = files.add(mkFName());
    std::unique_ptr<writer> w0(new writer(fname));
    w0->define<int>("x");
    EXPECT_TRUE(lockForWriting(w0.get()));
    std::string before = fileBytes(fname);

    EXPECT_EXCEPTION_MSG(writer(fname, WriterAccess::exclusive), std::exception, inUse);
    EXPECT_EXCEPTION_MSG(writeFileAs(fname, xInt), std::exception, inUse);
#if !defined(__APPLE__)
    // (on macOS an exception can't be thrown through compiled code)
    cc wc;
    EXPECT_EXCEPTION_MSG(wc.define("f", "writeFile(\"" + fname + "\") :: ((file _ {vs:[int]@?}))"), std::exception, inUse);
#endif
    EXPECT_TRUE(fileBytes(fname) == before);

    // and can be had once that writer is gone
    w0.reset();
    EXPECT_TRUE(writeFileAs(fname, xInt) != nullptr);
  }

  // a file writeFile has can't be taken by another writer
  {
    std::string fname = files.add(mkFName());
    cc wc;
    wc.define("f", "writeFile(\"" + fname + "\") :: ((file _ {vs:[int]@?}))");
    wc.compileFn<void()>("f.vs <- allocateArray(10L)")();

    std::unique_ptr<writer> w1(new writer(fname));
    EXPECT_FALSE(lockForWriting(w1.get()));
    EXPECT_EXCEPTION_MSG(writer(fname, WriterAccess::exclusive), std::exception, inUse);

    // readers are not writers
    reader r(fname);
    EXPECT_TRUE(r.isDefined("vs"));
  }

  // the file is taken before anything is written to it: an empty file that
  // another writer has is not initialized underneath it
  {
    std::string fname = files.add(mkFName());
    FdCloser fd(::open(fname.c_str(), O_RDWR | O_CREAT | O_TRUNC, 0600));
    EXPECT_TRUE(fd.fd >= 0);
    EXPECT_EQ(::flock(fd.fd, LOCK_EX | LOCK_NB), 0);

    EXPECT_EXCEPTION_MSG(writer(fname, WriterAccess::exclusive), std::exception, inUse);
    EXPECT_EXCEPTION_MSG(writeFileAs(fname, xInt), std::exception, inUse);
    struct stat sb;
    EXPECT_EQ(::stat(fname.c_str(), &sb), 0);
    EXPECT_EQ(static_cast<long>(sb.st_size), 0L);
  }

  // writers that don't ask for the file still share it, as they always have
  {
    std::string fname = files.add(mkFName());
    std::unique_ptr<writer> w0(new writer(fname, WriterAccess::exclusive));
    std::unique_ptr<writer> w1(new writer(fname));
    EXPECT_FALSE(lockForWriting(w1.get()));
    EXPECT_TRUE(lockForWriting(w0.get()));
  }
}

TEST(Storage, WriteFileAgainInOneProcessIsTheSameWriter) {
  // nothing closes the writer that writeFile makes, so a process that opens a
  // file with it a second time (a definition evaluated again, a second cc)
  // would refuse itself for as long as it ran. It gets the writer it already
  // has instead: one writer on the file, however many times it is asked for
  const MonoTypePtr xInt = fileStructure("x", primty("int"));
  FileRemover       files;

  std::string fname = files.add(mkFName());
  writer* w0 = writeFileAs(fname, xInt);
  EXPECT_TRUE(w0 == writeFileAs(fname, xInt));

  // (by the file, not by the name it was opened with)
  std::string alias = files.add(fname + ".alias");
  EXPECT_EQ(::link(fname.c_str(), alias.c_str()), 0);
  EXPECT_TRUE(w0 == writeFileAs(alias, xInt));

  // (and to any other writer it is still taken, once)
  EXPECT_EXCEPTION_MSG(writer(fname, WriterAccess::exclusive), std::exception, "file is open for writing by another process");

  // a handle finds its fields by their place in the type the file was opened
  // with, so the one writer can't also be had for other fields, and it holds
  // what the file says it does (see WriteFileAgainChecksTypesAgainstTheFile)
  EXPECT_EXCEPTION_MSG(writeFileAs(fname, fileStructure("y", primty("int"))), std::exception, "can't also be written with the fields");
  EXPECT_EXCEPTION_MSG(writeFileAs(fname, fileStructure("x", primty("double"))), std::exception, "Required field");
  EXPECT_FALSE(reader(fname).isDefined("y"));

  // another file at the same name is another file
  unlink(fname.c_str());
  writer* w1 = writeFileAs(fname, xInt);
  EXPECT_TRUE(w1 != w0);
  EXPECT_TRUE(w0 == writeFileAs(alias, xInt));

  // from scripts: two compilers, one file, and one open of it between them
  // (a second writer would be a second descriptor on the file)
  std::string sname = files.add(mkFName());
  cc c0, c1;
  c0.define("f", "writeFile(\"" + sname + "\") :: ((file _ {n:int}))");
  EXPECT_EQ(descriptorsOn(sname), size_t(1));
  c1.define("f", "writeFile(\"" + sname + "\") :: ((file _ {n:int}))");
  EXPECT_EQ(descriptorsOn(sname), size_t(1));
  c0.compileFn<void()>("f.n <- 42")();
  EXPECT_EQ(c1.compileFn<int()>("f.n")(), 42);
  EXPECT_TRUE(writeFileAs(sname, fileStructure("n", primty("int"))) != nullptr);
  EXPECT_EQ(descriptorsOn(sname), size_t(1));
}

TEST(Storage, WriteFileAgainChecksTypesAgainstTheFile) {
  // the writer that a second writeFile gets back was opened for the first
  // one's type, so the second one's has to be checked too, and against the
  // file, as it would be if the file were opened for it
  FileRemover files;
  std::string fname = files.add(mkFName());

  EXPECT_TRUE(writeFileAs(fname, fileStructure("x", primty("int"))) != nullptr);
  EXPECT_EXCEPTION_MSG(writeFileAs(fname, fileStructure("x", primty("double"))), std::exception, "Required field 'x :: double'");
  EXPECT_EXCEPTION_MSG(writeFileAs(fname, fileStructure("x", arrayty(primty("int")))), std::exception, "Required field");

  // a type is what it stands for, not what it is called: two compilers may
  // each have their own type by one name
  std::string oname = files.add(mkFName());
  MonoTypePtr asInt  = fileStructure("x", primty("pr741_t", primty("int")));
  MonoTypePtr asLong = fileStructure("x", primty("pr741_t", primty("long")));
  EXPECT_TRUE(show(asInt) == show(asLong));
  writer* w = writeFileAs(oname, asInt);
  EXPECT_TRUE(w == writeFileAs(oname, asInt));
  EXPECT_EXCEPTION_MSG(writeFileAs(oname, asLong), std::exception, "Required field");

  // and the fields are the same ones in the same order
  std::string rname = files.add(mkFName());
  auto xy = [](const char* a, const char* b) {
    return MonoTypePtr(Record::make(Record::Members{Record::Member(a, primty("int")), Record::Member(b, primty("int"))}));
  };
  writer* rw = writeFileAs(rname, xy("x", "y"));
  EXPECT_TRUE(rw == writeFileAs(rname, xy("x", "y")));
  EXPECT_EXCEPTION_MSG(writeFileAs(rname, xy("y", "x")), std::exception, "can't also be written with the fields");
}

// what opening a file says when it can't be opened
template <typename F>
static std::string failure(const F& open) {
  try {
    open();
  } catch (std::exception& ex) {
    return ex.what();
  }
  return "";
}

TEST(Storage, AFileThatCannotBeOpenedIsNotLeftTaken) {
  // a writer that takes its file as it opens it, and then can't make sense of
  // what is in it, has to give the file back: left open, it would hold the
  // file against every other writer until the process exited, and against
  // itself, so that the next attempt would report a file in use and not what
  // is wrong with the file
  FileRemover files;
  std::string fname = files.add(mkFName());
  {
    // (a variable whose type can't be decoded)
    fregion::imagefile* f = fregion::openFile(fname, false);
    fregion::addBinding(f, "bad", fregion::bytes{0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff}, fregion::findSpace(f, fregion::pagetype::data, sizeof(long), sizeof(long)));
    fregion::closeFile(f);
  }
  const MonoTypePtr xInt = fileStructure("x", primty("int"));

  std::string why = failure([&]() { writer w(fname, WriterAccess::exclusive); });
  EXPECT_TRUE(!why.empty());
  EXPECT_TRUE(why.find("open for writing") == std::string::npos);

  EXPECT_TRUE(failure([&]() { writer w(fname, WriterAccess::exclusive); }) == why);
  EXPECT_TRUE(failure([&]() { writeFileAs(fname, xInt); }) == why);
  EXPECT_TRUE(failure([&]() { writeFileAs(fname, xInt); }) == why);
  EXPECT_TRUE(failure([&]() { writer w(fname); }) == why);
  EXPECT_TRUE(failure([&]() { reader r(fname); }) == why);
  EXPECT_EQ(descriptorsOn(fname), size_t(0));

  // and anybody can have it
  FdCloser fd(::open(fname.c_str(), O_RDWR));
  EXPECT_TRUE(fd.fd >= 0);
  EXPECT_EQ(::flock(fd.fd, LOCK_EX | LOCK_NB), 0);
}

TEST(Storage, AForkedChildDoesNotGiveUpItsParentsFile) {
  // a process forked from one that has a file (and not replaced by exec, which
  // closes the file) shares the open file, and so the lock on it. Closing its
  // copy of the writer must not unlock the file under the writer in the parent
  const std::string inUse = "file is open for writing by another process";
  FileRemover files;
  std::string fname = files.add(mkFName());

  std::unique_ptr<writer> w(new writer(fname, WriterAccess::exclusive));
  *w->define<int>("x") = 42; // (and left mapped)

  pid_t child = fork();
  if (child == 0) {
    w.reset();
    _exit(0);
  }
  EXPECT_TRUE(child > 0);
  int  status = -1;
  bool exited = false;
  for (size_t i = 0; i < 1000 && !exited; ++i) {
    pid_t r = ::waitpid(child, &status, WNOHANG);
    exited  = r == child || (r < 0 && errno != EINTR);
    if (!exited) {
      std::this_thread::sleep_for(std::chrono::milliseconds(10));
    }
  }
  if (!exited) {
    ::kill(child, SIGKILL);
    ::waitpid(child, &status, 0);
  }
  EXPECT_TRUE(exited && WIFEXITED(status) && WEXITSTATUS(status) == 0);

  EXPECT_EXCEPTION_MSG(writer(fname, WriterAccess::exclusive), std::exception, inUse);
  EXPECT_TRUE(lockForWriting(w.get()));

  // closing the writer does give it up, though data out of the file was
  // still mapped when it was closed
  w.reset();
  FdCloser fd(::open(fname.c_str(), O_RDWR));
  EXPECT_TRUE(fd.fd >= 0);
  EXPECT_EQ(::flock(fd.fd, LOCK_EX | LOCK_NB), 0);
}

// whether any part of a file is mapped into this process (where that can be known)
// (by the file's inode and not its name: writers that are never closed, as
//  writeFile's are, keep mappings of files that had this name before it)
static bool isMapped(const std::string& path) {
  struct stat sb;
  if (::stat(path.c_str(), &sb) != 0) {
    return false;
  }
  std::ifstream maps("/proc/self/maps");
  std::string   line;
  while (std::getline(maps, line)) {
    // address perms offset dev inode path
    std::istringstream fields(line);
    std::string        address, perms, offset, dev, mpath;
    unsigned long long inode = 0;
    if ((fields >> address >> perms >> offset >> dev >> inode >> mpath) && inode == static_cast<unsigned long long>(sb.st_ino) && mpath == path) {
      return true;
    }
  }
  return false;
}

TEST(Storage, ClosingAFileUnmapsEveryMappingOfIt) {
  // a mapping that is too small for what is asked of it next is replaced by a
  // larger one from the same page, while data out of the first may still be
  // in use. The first has to be unmapped when the file is closed all the same:
  // on Linux a mapping keeps the file open, and a lock on the file with it
  FileRemover files;
  std::string fname = files.add(mkFName());

  const uint16_t v = HFREGION_CURRENT_FILE_FORMAT_VERSION;
  fregion::imagefile* f = fregion::openFile(fname, false, v, v, 1 /* map no more than is asked for */, true);
  try {
    size_t at = fregion::findSpace(f, fregion::pagetype::data, 3 * f->page_size, 1);
    EXPECT_EQ(at % f->page_size, size_t(0));

    char* small = fregion::mapFileData(f, at, f->page_size);
    small[0] = 'x';
    EXPECT_EQ(f->supersededMappings.size(), size_t(0));

    char* large = fregion::mapFileData(f, at, 3 * f->page_size);
    EXPECT_TRUE(large != small);
    EXPECT_EQ(f->supersededMappings.size(), size_t(1));
    EXPECT_TRUE(small[0] == 'x' && large[0] == 'x'); // (both still mapped)

    // giving back what came out of the first mapping leaves the second in place
    fregion::unmapFileData(f, small, f->page_size);
    large[2 * f->page_size] = 'y';
    EXPECT_TRUE(large[0] == 'x');
#if defined(__linux__)
    EXPECT_TRUE(isMapped(fname)); // (so that it means something that it isn't, below)
#endif
  } catch (...) {
    fregion::closeFile(f);
    throw;
  }
  fregion::closeFile(f);

  EXPECT_FALSE(isMapped(fname));
  FdCloser fd(::open(fname.c_str(), O_RDWR));
  EXPECT_TRUE(fd.fd >= 0);
  EXPECT_EQ(::flock(fd.fd, LOCK_EX | LOCK_NB), 0);
}

TEST(Storage, FilesAreNotInheritedByChildren) {
  // a process started by this one (pexec, spawn) has no use for a storage
  // file's descriptor, and one that kept a writer's would keep the lock that
  // the writer took for as long as it ran -- after the writer's own process
  // had exited, so that nothing could write the file again until the child
  // was gone too. The descriptor is closed by exec.
  FileRemover files;
  std::string fname = files.add(mkFName());

  std::unique_ptr<writer> w(new writer(fname, WriterAccess::exclusive));
  int wflags = ::fcntl(w->unsafeGetFD(), F_GETFD);
  EXPECT_TRUE(wflags != -1 && (wflags & FD_CLOEXEC) != 0);
  w->define<int>("x");
  w.reset();

  std::unique_ptr<writer> sw(new writer(fname));
  int swflags = ::fcntl(sw->unsafeGetFD(), F_GETFD);
  EXPECT_TRUE(swflags != -1 && (swflags & FD_CLOEXEC) != 0);
  sw.reset();

  reader r(fname);
  int rflags = ::fcntl(r.unsafeGetFD(), F_GETFD);
  EXPECT_TRUE(rflags != -1 && (rflags & FD_CLOEXEC) != 0);
}

TEST(Storage, Create) {
  std::string fname = mkFName();
  try {
    // make sure that we can create a file and write some stuff to it
    writer f(fname);

    int n = 1020;
    array<int>* vs = f.define<int>("vs", n);
    EXPECT_TRUE(vs != nullptr);
    EXPECT_TRUE(vs->size == 1020);

    initSeq(vs, 0, 0, n);
    EXPECT_EQ(sum(vs), sumFromTo(0, 1019));

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

typedef char fixarray[8];

DEFINE_STRUCT(SeriesTest,
  (int,                x),
  (double,             y),
  (const array<char>*, z),
  (bool,               b),
  (fixarray,           v)
              
);

TEST(Storage, RawSeriesAPI) {
  std::string fname = mkFName();
  try {
    // make sure that we can write struct data through the series API correctly
    writer f(fname);
    series<SeriesTest> ss(&c(), &f, "series_test");

    for (size_t i = 0; i < 10; ++i) {
      SeriesTest st;
      st.x = i;
      st.y = 3.14159 * static_cast<double>(i);
      st.z = makeString("string_" + str::from(i));
      st.b = true;
      memcpy(st.v, "12345678", 8);
      ss(st);
    }

    c().define("f", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_TRUE(c().compileFn<bool()>("[x|{x=x}<-f.series_test][:0] == [0..9]")());

    ss.clear();
    for (size_t i = 0; i < 5; ++i) {
      SeriesTest st;
      st.x = i;
      st.y = 3.14159 * static_cast<double>(i);
      st.z = makeString("string_" + str::from(i));
      st.b = true;
      memcpy(st.v, "12345678", 8);

      ss(st);
    }
    EXPECT_TRUE(c().compileFn<bool()>("[x|{x=x}<-f.series_test][:0] == [0..4]")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CSeriesAPI) {
  std::string fname = mkFName();
  try {
    // make sure that we can write struct data through the series API correctly
    writer f(fname);
    series<SeriesTest> ss(&c(), &f, "series_test", 100, StoredSeries::Compressed);

    for (size_t i = 0; i < 1000; ++i) {
      SeriesTest st;
      st.x = i;
      st.y = 3.14159 * static_cast<double>(i);
      st.z = makeString("string_" + str::from(i));
      st.b = i % 2 == 0;
      memcpy(st.v, st.z->data, 8);
      ss(st);
    }

    hobbes::cc c;
    c.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_TRUE(c.compileFn<bool()>("[x|{x=x}<-cf.series_test] == [0..999]")());
    EXPECT_TRUE(c.compileFn<bool()>("[b|{b=b}<-cf.series_test][:0] == [x%2==0|{x=x}<-cf.series_test][:0]")());
    EXPECT_TRUE(c.compileFn<bool()>("[v|{v=v}<-cf.series_test][:0] == [z[0:8]|{z=z}<-cf.series_test][:0]")());
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// (int64_t rather than long: fregion.H stores the fixed-width integer types, and on macOS 'long' isn't one of them)
DEFINE_STRUCT(SeriesTestWide,
  (int64_t, a),
  (int64_t, b),
  (int64_t, c),
  (int64_t, d)
);

static SeriesTestWide wideRow(long i) {
  SeriesTestWide st;
  st.a = i;
  st.b = 2*i;
  st.c = 3*i;
  st.d = 4*i;
  return st;
}

TEST(Storage, CSeriesNameKeepsItsType) {
  std::string fname = mkFName();
  try {
    // a compressed series is found by name, and its writer maps the stored model at the size that its own type needs
    // so make sure that a name already defined can't be written to as another type (or batch size)
    {
      writer f(fname);
      series<SeriesTestWide> ss(&c(), &f, "series_test", 100, StoredSeries::Compressed);
      for (long i = 0; i < 250; ++i) {
        ss(wideRow(i));
      }

      EXPECT_EXCEPTION(series<SeriesTest>(&c(), &f, "series_test", 100, StoredSeries::Compressed));
      EXPECT_EXCEPTION(series<SeriesTestWide>(&c(), &f, "series_test", 200, StoredSeries::Compressed));
    }

    // and that it can still be resumed as the type that it was defined with
    {
      writer f(fname);
      EXPECT_EXCEPTION(series<SeriesTest>(&c(), &f, "series_test", 100, StoredSeries::Compressed));

      series<SeriesTestWide> ss(&c(), &f, "series_test", 100, StoredSeries::Compressed);
      for (long i = 250; i < 500; ++i) {
        ss(wideRow(i));
      }
    }

    hobbes::cc c;
    c.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_TRUE(c.compileFn<bool()>("[a|{a=a}<-cf.series_test] == [0L..499L]")());
    EXPECT_TRUE(c.compileFn<bool()>("[d|{d=d}<-cf.series_test] == [4L*a|{a=a}<-cf.series_test]")());
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CSeriesResumesFromCWriter) {
  std::string fname = mkFName();
  try {
    // fregion::cwriter encodes the same series type with different bytes
    // make sure that a series it defined is still resumed (and still only as its own type)
    {
      hobbes::fregion::cwriter w(fname);
      auto& xs = w.series<SeriesTestWide>("series_test", 100);
      for (long i = 0; i < 250; ++i) {
        xs(wideRow(i));
      }
    }
    {
      writer f(fname);
      EXPECT_EXCEPTION(series<SeriesTest>(&c(), &f, "series_test", 100, StoredSeries::Compressed));

      series<SeriesTestWide> ss(&c(), &f, "series_test", 100, StoredSeries::Compressed);
      for (long i = 250; i < 500; ++i) {
        ss(wideRow(i));
      }
    }

    hobbes::cc c;
    c.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_TRUE(c.compileFn<bool()>("[a|{a=a}<-cf.series_test] == [0L..499L]")());
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, Modify) {
  std::string fname = mkFName();
  try {
    // make a file with a sequence in it, which we extend with a second writer, then make sure that the unified view is visible
    writer f0(fname);
    int n = 1020;
    array<int>* vs = f0.define<int>("vs", n);
    initSeq(vs, 0, 0, n / 2);
    EXPECT_EQ(sum(vs), sumFromTo(0, (1020/2) - 1));

    writer f1(fname);
    array<int>* vs2 = f1.lookup<array<int>*>("vs");
    EXPECT_EQ(sum(vs2), sumFromTo(0, (1020/2) - 1));
    initSeq(vs2, n / 2, n / 2, n);

    reader f2(fname);
    array<int>* vs3 = f2.lookup<array<int>*>("vs");
    EXPECT_EQ(sum(vs3), sumFromTo(0, 1019));

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, Inference) {
  cc c;
  EXPECT_EQ(show(c.unsweetenExpression(c.readExpr("newPrim() :: (StoreInto () {a:int,b:[char]} z) => z"))->type()), "{ a:int, b:[char]@? }");
}

// A record with a member that can't be stored has no storage type, and each
// step of finding that out asks about the rest of the record several times
// (two overlapping instances, each refined in two rounds). The answer that
// there is none was worked out again each time, so the time to refuse a record
// went up fourfold for each field ahead of the one at fault: minutes for six
// ints and a function. hog asks this about whatever type a producer declares.
// These are 12 fields, a function under an array, and a tuple, which is
// resolved the same way.
TEST(Storage, UnstorableRecordIsRefusedWithoutDelay) {
  cc lc;

  Record::Members ms;
  MonoTypes       ts;
  for (size_t i = 0; i < 12; ++i) {
    ms.push_back(Record::Member("x" + str::from(i), primty("int")));
    ts.push_back(primty("int"));
  }
  MonoTypePtr storable(Record::make(ms));
  MonoTypePtr fn(functy(list(primty("int")), primty("int")));

  const auto t0 = std::chrono::steady_clock::now();

  ms.push_back(Record::Member("f", fn));
  EXPECT_EXCEPTION_MSG(storeAs(&lc, Record::make(ms)), std::exception, "Cannot determine storage type");
  EXPECT_EXCEPTION_MSG(storeAs(&lc, Record::make(ms)), std::exception, "Cannot determine storage type");
  ms.back() = Record::Member("f", arrayty(fn));
  EXPECT_EXCEPTION_MSG(storeAs(&lc, Record::make(ms)), std::exception, "Cannot determine storage type");
  ts.push_back(fn);
  EXPECT_EXCEPTION_MSG(storeAs(&lc, tuplety(ts)), std::exception, "Cannot determine storage type");

  // (milliseconds, against hours)
  EXPECT_TRUE(std::chrono::steady_clock::now() - t0 < std::chrono::seconds(30));

  // and what can be stored still is
  EXPECT_EQ(show(storeAs(&lc, storable)), show(storable));
}

TEST(Storage, StoredTypesWithEmbeddedExpressionsAreRefused) {
  // a file reference stored in a file is 'T@?', and is completed with the
  // reader's own file when a field is projected. A stored type that names
  // its file itself -- as an expression, which 'load' would compile -- does not
  // come from a writer, and must not get as far as the compiler, wherever in
  // the type the expression is
  MonoTypePtr f   = texpr(var("f", LexicalAnnotation::null()));
  MonoTypePtr ref = fileRefTy(arrayty(primty("long")), f);

  MonoTypes stored;
  stored.push_back(ref);
  stored.push_back(tuplety(list(primty("int"), ref)));
  stored.push_back(primty("p", ref));
  stored.push_back(tapp(primty("pseq", tabs(str::strings("x"), ref)), list(primty("long"))));

  cc rc;
  for (const auto& ty : stored) {
    std::string fname = mkFName();
    try {
      {
        writer w(fname);
        w.unsafeDefine("ok", fileRefTy(arrayty(primty("long"))));
      }
      {
        reader r(fname); // the control: an ordinary reference
        EXPECT_TRUE(r.isDefined("ok"));
      }
      {
        writer w(fname);
        w.unsafeDefine("xs", ty);
      }
      EXPECT_EXCEPTION(reader(fname).size());
      EXPECT_EXCEPTION(writer(fname).size());
      EXPECT_EXCEPTION(rc.compileFn<void()>("let x = (inputFile :: (LoadFile \"" + fname + "\" w) => w) in ()"));

      unlink(fname.c_str());
    } catch (...) {
      unlink(fname.c_str());
      throw;
    }
  }
}

// A file is refused for a stored type with an expression in it only once that
// type has been decoded, and decoding it interns the expression, for everyone
// who writes the same one afterwards (TExpr::make). An encoded expression has
// a type annotated on every node, and what a refused file left behind used to
// be the expression that a program's own file references were made with
// afterwards, typed as the file liked. The type is still left behind, but it
// holds a copy of the expression that has no types.
TEST(Storage, ARefusedFileLeavesNoTypesBehindOnItsExpressions) {
  auto la = LexicalAnnotation::null();
  std::string fname = mkFName();
  try {
    {
      writer w(fname);

      // 'feed' is the second field of 'refusedMarket', and a long, says the file
      ExprPtr rec = var("refusedMarket", la);
      rec->type(qualtype(Record::make(Record::Members{Record::Member("sizes", primty("long")), Record::Member("feed", primty("long"))})));
      ExprPtr feed(new Proj(rec, "feed", la));
      feed->type(qualtype(primty("long")));
      w.unsafeDefine("zz", fileRefTy(arrayty(primty("long")), texpr(feed)));
    }
    compactMTypeMemory(); // from here on this expression is known from the file, if it is known at all

    EXPECT_EXCEPTION(reader(fname).size());

    ExprPtr mine(new Proj(var("refusedMarket", la), "feed", la));
    const TExpr* shared = is<TExpr>(texpr(mine));
    EXPECT_TRUE(shared != nullptr);

    // (it is the file's expression that the next one to write it gets, or
    // there is nothing to look at here)
    EXPECT_TRUE(shared->expr().get() != mine.get());

    const Proj* sprj = is<Proj>(shared->expr());
    EXPECT_TRUE(sprj != nullptr);
    EXPECT_TRUE(sprj->type() == QualTypePtr());
    EXPECT_TRUE(sprj->record()->type() == QualTypePtr());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// A file reference carries the expression that yields its file, and a load
// through it compiles that expression. The expression comes out of a type,
// where it is shared by everyone who writes the same one, so the node that
// reaches the compiler is not the one that was typed with the program being
// compiled, and what is annotated on any such node cannot be what the load
// is compiled from: it is typed again, for the compiler's own globals, and has
// to be a file there.
//
// The annotations planted here are ones that an unfixed compiler stops on (a
// record without the field, a file without the series) rather than ones it
// would generate a wrong load from.
TEST(Storage, FileReferencesAreCompiledWithTheProgramsOwnTypes) {
  auto la = LexicalAnnotation::null();
  std::string fname = mkFName();
  try {
    {
      writer w(fname);
      std::vector<long> prices = {101, 102, 103};
      *w.define<fileref<array<long>*>>("prices") = w.store(prices.begin(), prices.end());
    }

    // somebody else's 'sfrMarket.feed', where sfrMarket has no such field ...
    ExprPtr rec = var("sfrMarket", la);
    rec->type(qualtype(Record::make(Record::Members{Record::Member("sizes", primty("long"))})));
    ExprPtr feed(new Proj(rec, "feed", la));
    feed->type(qualtype(primty("long")));
    MonoTypePtr theirFeed = texpr(feed);

    // ... and their 'signals(sfrFeed)', of a file with nothing in it
    ExprPtr file = var("sfrFeed", la);
    file->type(qualtype(tapp(primty("file"), list(tlong(0), Record::make(Record::Members{Record::Member("other", primty("long"))})))));
    MonoTypePtr theirSignals = texpr(fncall(var("signals", la), list(file), la));

    cc rc;
    rc.define("sfrFeed",   "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    rc.define("sfrMarket", "{ feed = sfrFeed, sizes = 3L }");
    rc.define("sfrLong",   "42L");

    EXPECT_EQ(rc.compileFn<long()>("sum(load(sfrMarket.feed.prices))")(), 101L + 102L + 103L);
    EXPECT_EQ(rc.compileFn<long()>("sum(load(sfrFeed.prices))")(), 101L + 102L + 103L);

    // the type of a signal handler is worked out from the file expression too
    // (compiled only: running it would install a watch on the file)
    rc.compileFn<void()>("signals(sfrFeed).prices <- (\\_.true)");

    // a reference whose expression is not a file is not loaded through
    // (compiled only, where it has to be refused: the long would be the reader)
    auto loadThrough = [&](const std::string& vn) {
      return fncall(
        var("load", la),
        list(assume(fncall(var("unsafeCast", la), list(constant(0L, la)), la), fileRefTy(arrayty(primty("long")), texpr(var(vn, la))), la)),
        la
      );
    };
    rc.compileFn<const array<long>*()>(loadThrough("sfrFeed"));
    EXPECT_EXCEPTION_MSG(rc.compileFn<const array<long>*()>(loadThrough("sfrLong")), std::exception, "Not a file at global scope");
    EXPECT_EXCEPTION_MSG(rc.compileFn<const array<long>*()>(loadThrough("sfrUndefined")), std::exception, "Cannot type expression at global scope");

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// A decoded quoted expression is not the expression of a program that merely
// prints like it. A variable whose name has a dot in it prints like a field
// access, and a type description that quotes one, decoded before a program
// first wrote that field access, used to be what the program's file reference
// was made with: the load through it was then typed as a variable that nobody
// defined, and refused, for as long as anything held the description's type.
TEST(Storage, ADecodedExpressionThatPrintsLikeAFileExpressionIsNotThatExpression) {
  auto la = LexicalAnnotation::null();
  std::string fname = mkFName();
  try {
    {
      writer w(fname);
      std::vector<long> prices = {101, 102, 103};
      *w.define<fileref<array<long>*>>("prices") = w.store(prices.begin(), prices.end());
    }

    // [TExpr][length][a variable named 'dfcMarket.feed'], put together by hand
    // so that the decoder is the first to make a type of it
    std::vector<uint8_t> ebs;
    encode(var("dfcMarket.feed", la), &ebs);
    const int    tag = TExpr::type_case_id;
    const size_t len = ebs.size();
    std::vector<unsigned char> enc(sizeof(tag) + sizeof(len));
    memcpy(&enc[0], &tag, sizeof(tag));
    memcpy(&enc[sizeof(tag)], &len, sizeof(len));
    enc.insert(enc.end(), ebs.begin(), ebs.end());

    MonoTypePtr theirs = decode(enc); // (held throughout)
    const TExpr* te = is<TExpr>(theirs);
    EXPECT_TRUE(te != nullptr);
    EXPECT_TRUE(is<Var>(te->expr()) != nullptr);

    cc rc;
    rc.define("dfcFeed",   "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    rc.define("dfcMarket", "{ feed = dfcFeed, sizes = 3L }");
    rc.define("dfcOther",  "{ feed = dfcFeed, sizes = 3L }");

    // the load through the record that the description named is the
    // program's own, like the one through a record that it did not name.
    // (These are run. The description is of a bare variable: it carries no
    // types, and nothing here is laid out by anything but the program's own.
    // Without the change the second does not compile -- its file expression
    // is then the description's variable, which nobody defined, and typing
    // that at global scope is refused -- so it would not run either.)
    EXPECT_EQ(rc.compileFn<long()>("sum(load(dfcOther.feed.prices))")(),  101L + 102L + 103L);
    EXPECT_EQ(rc.compileFn<long()>("sum(load(dfcMarket.feed.prices))")(), 101L + 102L + 103L);

    // and the description's type is still what it was, and not the program's
    EXPECT_TRUE(is<Var>(te->expr()) != nullptr);
    MonoTypePtr mine = texpr(ExprPtr(new Proj(var("dfcMarket", la), "feed", la)));
    EXPECT_EQ(show(mine), show(theirs));
    EXPECT_TRUE(mine != theirs);

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// Compiling a field access on a file must not cost in proportion to the size
// of the file's root record. Structured log files can have hundreds of series,
// and each access also tries generic SLookup instances (shorthand an
// application might define, like "pt"/"pa"/"dn" here), which fail to unify.
// The type checker used to render the whole file type into the message of each
// of those failures, only for the instance search to discard it, so the cost
// of an access grew with the width of the file's record.
//
// This counts rather than times: the accesses must raise unification failures
// (or the test is checking nothing) and must render none of their messages.
TEST(Storage, FieldAccessRendersNoDiscardedUnificationFailures) {
  const size_t seriesCount = 24;
  const size_t accesses    = 12;

  std::string fname = mkFName();
  try {
    std::ostringstream fty;
    fty << "((file _ {";
    for (size_t i = 0; i < seriesCount; ++i) {
      fty << (i == 0 ? "" : ", ") << "s" << i << ":[";
      switch (i % 3) {
      case 0:  fty << "{time:long, px" << i << ":double, qty" << i << ":long, side:|buy, sell|}"; break;
      case 1:  fty << "(long * |ok" << i << ":int, err" << i << ":[char]@?|)"; break;
      default: fty << "([char]@? * byte)"; break;
      }
      fty << "]@?";
    }
    fty << "}))";

    {
      cc wc;
      wc.define("f", "writeFile(\"" + fname + "\") :: " + fty.str());
    }

    cc rc;
    rc.define("g", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    compile(&rc, rc.readModule(
      "instance SLookup t \"pt\" () where\n  slookup _ = ()\n"
      "instance SLookup t \"pa\" () where\n  slookup _ = ()\n"
      "instance SLookup [(()+t)] \"dn\" [t] where\n  slookup = dropNulls\n"));

    size_t raised   = unify_type_mismatch::raised();
    size_t rendered = unify_type_mismatch::rendered();
    for (size_t j = 0; j < accesses; ++j) {
      rc.define("a" + str::from(j), "g.s" + str::from((j * 7) % seriesCount));
    }
    raised   = unify_type_mismatch::raised()   - raised;
    rendered = unify_type_mismatch::rendered() - rendered;

    // at least one failed candidate per access
    EXPECT_TRUE(raised >= accesses);
    EXPECT_EQ(rendered, size_t(0));

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, Scripting) {
  std::string fname = mkFName();
  try {
    static int n = 1020;

    cc wc;
    wc.define("f", "writeFile(\"" + fname + "\") :: ((file _ {vs:[int]@?}))");
    wc.compileFn<void()>("f.vs <- allocateArray(" + str::from(n) + "L)")();
    array<int>* vs = wc.compileFn<array<int>*()>("load(f.vs)")();
    initSeq(vs, 0, 0, n);

    cc rc;
    rc.define("f", "readFile(\"" + fname + "\") :: ((file _ {vs:[int]@?}))");
    EXPECT_EQ(rc.compileFn<int()>("sum(load(f.vs))")(), sumFromTo(0, n - 1));

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, Alignment) {
  std::string fname = mkFName();
  try {
    writer f(fname);
    auto*        s = f.define<short>("s");
    int*          i = f.define<int>("i");
    auto*       d = f.define<double>("d");
    array<int>*   a = f.define<int>("a", 100);
    auto* r = f.define<fileref<int>>("r");

    EXPECT_EQ(reinterpret_cast<size_t>(s)%sizeof(short),  size_t(0));
    EXPECT_EQ(reinterpret_cast<size_t>(i)%sizeof(int),    size_t(0));
    EXPECT_EQ(reinterpret_cast<size_t>(d)%sizeof(double), size_t(0));
    EXPECT_EQ(reinterpret_cast<size_t>(a)%sizeof(size_t), size_t(0));
    EXPECT_EQ(reinterpret_cast<size_t>(r)%sizeof(size_t), size_t(0));
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

DEFINE_STRUCT(
  Point,
  (double, x),
  (double, y)
);

DEFINE_STRUCT(
  Box,
  (Point, topLeft),
  (Point, botRight)
);

DEFINE_STRUCT(
  Food,
  (std::string, name),
  (double,      price),
  (double,      weight),
  (Box,         packAs)
);

DEFINE_VARIANT(
  Vehicle,
  (Car,   std::string),
  (Feet,  int),
  (Cat,   double),
  (Horse, short)
);

DEFINE_VARIANT_WITH_LABELS(
  IntOrDouble,
  (left,  .f0, int),
  (right, .f1, double)
);

void expectAligned(fregion::imagefile* f, const std::string& n, size_t alignment) {
  auto b = f->bindings.find(n);
  if (b == f->bindings.end()) {
    throw std::runtime_error("File doesn't define '" + n + "', test error");
  }
  if (b->second.offset%alignment != 0) {
    throw std::runtime_error("The data for '" + n + "' is stored at " + str::from(b->second.offset) + " but should be aligned to " + str::from(alignment) + " (slipped by " + str::from(b->second.offset%alignment) + ")");
  }
}

double randV(double s) {
  return s * (static_cast<double>(rand())/static_cast<double>(RAND_MAX));
}

TEST(Storage, FRegionAlignment) {
  std::string fname = mkFName();
  fregion::writer f(fname);
# define FRALIGN_TEST(n) \
    f.define(#n, n); \
    expectAligned(f.fileData(), #n, fregion::store<decltype(n)>::alignment())

  try {
    std::array<int, 42> someInts;
    FRALIGN_TEST(someInts);

    int oneInt{};
    FRALIGN_TEST(oneInt);

    std::pair<int,double> intAndDouble;
    FRALIGN_TEST(intAndDouble);
  
    Food favFood;
    favFood.name = "chicken";
    favFood.price = 3.14159;
    favFood.weight = 4.2;
    favFood.packAs.topLeft.x  = -20;
    favFood.packAs.topLeft.y  =  20;
    favFood.packAs.botRight.x =  20;
    favFood.packAs.botRight.y = -20;
    FRALIGN_TEST(favFood);
    
    std::vector<Food> availFoods;
    for (size_t i = 0; i < 10; ++i) {
      static std::string names[]  = { "hot dog", "hamburger", "samosa", "egg drop soup", "pizza", "salad", "cake", "ice cream", "haggis", "bagel" };
      static double      prices[] = {       3.2,         9.1,      2.3,            10.4,     1.1,     7.0,   11.9,         0.5,    -31.4,     4.1 };

      Food f;
      f.name  = names[i%(sizeof(names)/sizeof(names[0]))];
      f.price = prices[i%(sizeof(prices)/sizeof(prices[0]))];
      f.weight = randV(100.0);
      f.packAs.topLeft.x  = randV(100.0);
      f.packAs.topLeft.y  = randV(100.0);
      f.packAs.botRight.x = randV(100.0);
      f.packAs.botRight.y = randV(100.0);
      availFoods.push_back(f);
    }
    FRALIGN_TEST(availFoods);

    Vehicle favVehicle = Vehicle::Feet(20);
    FRALIGN_TEST(favVehicle);

    std::vector<Vehicle> vehicles;
    for (size_t i = 0; i < 20; ++i) {
      switch (static_cast<int>(randV(1000.0)) % 4) {
      case 0:
        vehicles.push_back(Vehicle::Car("red"));
        break;
      case 1:
        vehicles.push_back(Vehicle::Feet(randV(70)));
        break;
      case 2:
        vehicles.push_back(Vehicle::Cat(randV(99)));
        break;
      case 3:
        vehicles.push_back(Vehicle::Horse(randV(42)));
        break;
      }
    }
    FRALIGN_TEST(vehicles);

    IntOrDouble intOrDouble = IntOrDouble::left(42);
    FRALIGN_TEST(intOrDouble);
 
    std::array<IntOrDouble, 20> someIntsOrDoubles;
    FRALIGN_TEST(someIntsOrDoubles);

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, GrowAwayFromReader) {
  std::string fname = mkFName();
  try {
    // start the writer with a small array
    cc wc;
    wc.define("f", "writeFile(\"" + fname + "\") :: ((file _ {vs:[int]@?}))");
    wc.compileFn<void()>("f.vs <- allocateArray(1L)")();
    wc.compileFn<void()>("do { vs = load(f.vs); vs[0] <- 1; unsafeSetLength(vs, 1L); }")();

    // start the reader and bind file variables
    cc rc;
    rc.define("f", "readFile(\"" + fname + "\") :: ((file _ {vs:[int]@?}))");

    // at this point we've got an array of length 1 that sums to 1
    EXPECT_TRUE(rc.compileFn<bool()>("length(load(f.vs)) == 1 and sum(load(f.vs)) == 1")());

    // now update the file so that it grows away from the reader's current state
    //  (the new array will be filled with 0s automatically)
    size_t nlen = 10000;
    wc.compileFn<void()>("f.vs <- allocateArray(" + str::from(nlen) + "L)")();
    wc.compileFn<void()>("do { vs = load(f.vs); vs[" + str::from(nlen - 1) + "] <- 8675309; unsafeSetLength(vs, " + str::from(nlen) + "L); }")();

    // and make sure that the reader sees this new state correctly
    EXPECT_TRUE(rc.compileFn<bool()>("length(load(f.vs)) == " + str::from(nlen) + " and sum(load(f.vs)) == 8675309")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, EarlyStaging) {
  std::string fname = mkFName();
  try {
    cc wc;
    wc.define("f", "writeFile(\"" + fname + "\") :: ((file _ {vs:[int]@?}))");
    wc.compileFn<void()>("f.vs <- allocateArray(100L)")();

    cc rc;
    rc.define("f", "inputFile :: (LoadFile \"" + fname + "\" x) => x");
    EXPECT_TRUE(rc.compileFn<bool()>("length(load(f.vs)) == 100")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// this test is currently disabled on Linux because our CI environment suddenly made inotify unreliable
// it could be related to this: https://william-yeh.net/post/2019/06/inotify-in-containers/
#ifndef BUILD_LINUX
TEST(Storage, ScriptSignals) {
  std::string fname = mkFName();
  try {
    // start the writer with an array
    cc wc;
    wc.define("f", "writeFile(\"" + fname + "\") :: ((file _ {vs:[int]@?}))");
    wc.compileFn<void()>("do{f.vs <- allocateArray(1000L);unsafeSetLength(load(f.vs),0L);}")();
    
    // (the length is raised before the element is written: an index is
    // compared with the length, so a write to the cell past it is refused)
    wc.define("pushv", "\\f vs v.do { lvs = load(vs); n = length(lvs); unsafeSetLength(lvs, n + 1); lvs[n] <- v; signalUpdate(f); }");
    auto pushv = wc.compileFn<void(int)>("x", "pushv(f, f.vs, x)");

    // start a reader with a watch on the writer's array set to increment a couple of local values
    cc rc;
    std::pair<long, int> lensum(0, 0);
    rc.bind("lensum", &lensum);
    rc.define("f", "readFile(\"" + fname + "\") :: ((file _ {vs:[int]@?}))");
    rc.compileFn<void()>("addFileSignal(f.vs, \\_.do{lensum.0 <- length(load(f.vs));lensum.1 <- sum(load(f.vs)); return true})")();

    // now write a few changes and make sure that they're detected
    pushv(0);
    EXPECT_TRUE(stepEventLoop(30000));
    EXPECT_EQ(lensum.first,  1);
    EXPECT_EQ(lensum.second, 0);

    pushv(1);
    EXPECT_TRUE(stepEventLoop(30000));
    EXPECT_EQ(lensum.first,  2);
    EXPECT_EQ(lensum.second, 1);

    pushv(2);
    EXPECT_TRUE(stepEventLoop(30000));
    EXPECT_EQ(lensum.first,  3);
    EXPECT_EQ(lensum.second, 3);

    pushv(3);
    EXPECT_TRUE(stepEventLoop(30000));
    EXPECT_EQ(lensum.first,  4);
    EXPECT_EQ(lensum.second, 6);

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}
#endif

TEST(Storage, CppSignals) {
  std::string fname = mkFName();
  try {
    writer w(fname);
    *w.define<int>("x") = 42;
    w.signalUpdate();

    reader r(fname);
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, Comprehensions) {
  std::string fname = mkFName();
  try {
    cc wc;
    wc.define("f", "writeFile(\"" + fname + "\") :: ((file _ {vs:(^x.(()+([int]@?*x@?)))@?}))");
    wc.compileFn<void()>("f.vs <- store(roll(|0=()|) :: (^x.(()+([int]@f*x@f))))")();

    // for now, make sure that we can just compile a comprehension over a stored rope
    EXPECT_TRUE(wc.compileFn<bool()>("let _ = [x | x <- f.vs, x > 20] in true")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// A comprehension over a stored series walks each batch where it lies in the
// file mapping, and the count of the newest batch goes up under the reader
// while a writer appends to it. The result used to be sized from that count
// and the walk ended on the count as read again at every step, so a record
// that arrived during the walk was stored past the end of the result.
// Appending from inside the comprehension makes the race deterministic: a
// walk must visit the records that were there when it began, and no more.
using GrowingRecord = std::pair<size_t, size_t>;
static series<GrowingRecord>* growingSeries       = nullptr;
static size_t                 growingSeriesVisits = 0;

static size_t appendToGrowingSeries(size_t x) {
  ++growingSeriesVisits;
  (*growingSeries)(GrowingRecord(x, 0));
  return x;
}

TEST(Storage, ComprehensionsOverGrowingSeries) {
  std::string fname = mkFName();
  try {
    writer w(fname);
    cc rc;
    series<GrowingRecord> xs(&rc, &w, "xs", 32);
    growingSeries = &xs;

    size_t n = 3;
    for (size_t i = 0; i < n; ++i) {
      xs(GrowingRecord(i, 0));
    }

    rc.bind("appendToGrowingSeries", &appendToGrowingSeries);
    rc.define("f", "inputFile :: (LoadFile \"" + fname + "\" w) => w");

    // a plain map, a guard and a refutable pattern each have a loop of their own
    //  (every walk doubles the series, and all of it stays in the first batch)
    const char* walks[] = {
      "size([appendToGrowingSeries(x) | (x, _) <- f.xs])",
      "size([x | (x, _) <- f.xs, appendToGrowingSeries(x) < 3L])",
      "size([appendToGrowingSeries(x) | (x, 0L) <- f.xs])"
    };
    for (const char* walk : walks) {
      growingSeriesVisits = 0;
      EXPECT_EQ(rc.compileFn<size_t()>(walk)(), n);
      EXPECT_EQ(growingSeriesVisits, n);
      n += growingSeriesVisits;
    }

    growingSeries = nullptr;
    unlink(fname.c_str());
  } catch (...) {
    growingSeries = nullptr;
    unlink(fname.c_str());
    throw;
  }
}

// The count of a batch in a stored series goes up as its writer adds to it, so
// a lookup has to take it once: with one read to decide that the index is past
// the batch and another to subtract from the index, a count that went up in
// between gave a negative index into the next batch, and the element read was
// from outside of it. Here the batches are ones whose size is what this test
// says next, so the count goes up at exactly that point.
static std::vector<long> batchSizes;
static size_t            batchSizesRead = 0;
static std::vector<long> batchIndexes;

static long nextBatchSize() {
  return batchSizes[std::min(batchSizesRead++, batchSizes.size() - 1)];
}

static long noteBatchIndex(long i) {
  batchIndexes.push_back(i);
  return i;
}

TEST(Storage, SeriesLookupsReadEachCountOnce) {
  std::string fname = mkFName();
  try {
    writer w(fname);
    cc rc;
    RawStoredSeries xs(&rc, &w, "xs", lift<size_t, true>::type(rc), 4);
    for (size_t i = 100; i < 106; ++i) {
      xs.record(&i);
    }

    rc.define("f", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_EQ(rc.compileFn<size_t()>("element(f.xs, 1L)")(), size_t(105));
    EXPECT_EQ(rc.compileFn<size_t()>("element(load(f.xs.t), 1L)")(), size_t(104));
    EXPECT_EQ(rc.compileFn<size_t()>("size(elements(f.xs, 0L, 3L))")(), size_t(3));

    rc.bind("nextBatchSize", &nextBatchSize);
    rc.bind("noteBatchIndex", &noteBatchIndex);
    compile(&rc, rc.readModule(
      "data growingBatch = long\n"
      "instance Array growingBatch long where\n"
      "  size     _     = nextBatchSize()\n"
      "  element  _ i   = noteBatchIndex(i)\n"
      "  elementM _ i   = just(noteBatchIndex(i))\n"
      "  elements _ i e = repeat(0L, e-i)\n"
      "growing :: (^x.(()+((carray a n)@f*x@f))) -> (^x.(()+(growingBatch@f*x@f)))\n"
      "growing = unsafeCast\n"
    ));

    // the first batch has one element when it is passed over, and another by the time it would be counted again:
    // element 1 is then the newest of the four in the second batch
    for (const char* e : { "element(growing(load(f.xs.t)), 1L)", "fromMaybe(-1L, elementM(growing(load(f.xs.t)), 1L))" }) {
      batchSizes     = {1, 2, 4};
      batchSizesRead = 0;
      batchIndexes.clear();
      EXPECT_EQ(rc.compileFn<long()>(e)(), 1L);
      EXPECT_EQ(batchSizesRead, size_t(2));
      EXPECT_TRUE(batchIndexes == std::vector<long>{1});
    }

    // a slice takes what it counted from the first batch, and the rest from the second
    batchSizes     = {2, 3};
    batchSizesRead = 0;
    EXPECT_EQ(rc.compileFn<long()>("size(elements(growing(load(f.xs.t)), 0L, 3L))")(), 3L);

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// The same for an array that is copied into a file: the space taken for it, the
// elements copied and the length it is given are all by one read of its length.
static array<long>* arrayBeingStored = nullptr;

static long growArrayBeingStored() {
  arrayBeingStored->size = 4;
  return 7;
}

TEST(Storage, StoredArraysReadTheirLengthOnce) {
  std::string fname = mkFName();
  try {
    cc wc;
    wc.bind("growArrayBeingStored", &growArrayBeingStored);
    compile(&wc, wc.readModule(
      "data growing = [long]\n"
      "instance StorageType growing long\n"
      "instance StoreAs w growing long where\n"
      "  storeAs _ _ = growArrayBeingStored()\n"
    ));
    wc.define("f", "writeFile(\"" + fname + "\") :: ((file _ {n:long}))");

    arrayBeingStored = makeArray<long>(4);
    for (size_t i = 0; i < 4; ++i) {
      arrayBeingStored->data[i] = 0;
    }
    arrayBeingStored->size = 2;
    EXPECT_TRUE(wc.compileFn<bool(array<long>*)>("xs", "pload(f, storeAs(f, unsafeCast(xs) :: [growing]) :: ([long]@?)) == [7L, 7L]")(arrayBeingStored));
    EXPECT_EQ(arrayBeingStored->size, size_t(4));
    arrayBeingStored = nullptr;
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, Lift) {
  std::string fname = mkFName();
  try {
    writer w(fname);

    // make sure that type lifting works for arrays of pairs
    auto* xs = w.define< std::pair<int, double> >("xs", 100);
    for (size_t i = 0; i < 100; ++i) {
      xs->data[i].first  = i+1;
      xs->data[i].second = static_cast<double>(i);
    }
    xs->size = 100;

    cc rc;
    rc.define("f", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_EQ(rc.compileFn<int()>("sum([x|(x,_)<-f.xs])")(), 5050);

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

DEFINE_ENUM(
  FRTestFood,
  (Hamburger),
  (HotDog),
  (Pickle)
);

DEFINE_VARIANT(
  MStr,
  (nothing, char),
  (just,    std::string)
);

using FRStrArr = std::array<std::string, 2>;

DEFINE_STRUCT(
  FRTest,
  (int,                      x),
  (double,                   y),
  (std::vector<std::string>, z),
  (FRTestFood,               u),
  (MStr,                     v),
  (FRStrArr,                 w)
);

TEST(Storage, FRegionCompatibility) {
  std::string fname = mkFName();
  try {
    fregion::writer f(fname);
    auto& s = f.series<FRTest>("frtest");
    for (size_t i = 0; i < 1000; ++i) {
      FRTest t;
      t.x = static_cast<int>(i);
      t.y = 3.14159*static_cast<double>(i);
      t.z.emplace_back("a");
      t.z.emplace_back("b");
      t.z.emplace_back("c");
      t.u = FRTestFood::HotDog();
      t.v = MStr::just("chicken");
      t.w[0] = "a";
      t.w[1] = "b";
      s(t);
    }

    EXPECT_TRUE(isDBFile(fname));

    cc rc;
    rc.define("f", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_EQ(rc.compileFn<size_t()>("size([() | x <- f.frtest, x.z == [\"a\", \"b\", \"c\"] and x.u === |HotDog| and x.v matches |just=\"chicken\"| and x.w == [\"a\", \"b\"]])")(), size_t(1000));

    fregion::reader rf(fname);
    auto rs = rf.series<FRTest>("frtest");
    FRTest t;
    size_t j = 0;
    while (rs.next(&t)) {
      EXPECT_EQ(t.x, static_cast<int>(j));
      ++j;
    }
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// variants whose payloads all have an alignment below the tag's
using FRCusip = std::array<char, 9>;
using FRSedol = std::array<char, 7>;

DEFINE_VARIANT(
  FRSecurityId,
  (cusip, FRCusip),
  (sedol, FRSedol)
);

DEFINE_STRUCT(
  FROrder,
  (FRSecurityId, id),
  (char,         side)
);

template <typename T>
static void expectStoreSizeIsMemorySize() {
  EXPECT_EQ(fregion::store<T>::size(), sizeof(T));
  EXPECT_EQ(fregion::store<T>::size(), ty::sizeOf(fregion::store<T>::storeType()));
}

TEST(Storage, FRegionVariantSizeCountsPaddingForItsTag) {
  // values of these types are copied whole, so what is reserved for one in a file has to be all of it
  expectStoreSizeIsMemorySize<FRSecurityId>();
  expectStoreSizeIsMemorySize<FROrder>();
  expectStoreSizeIsMemorySize<std::array<FRSecurityId, 8>>();
  expectStoreSizeIsMemorySize<std::pair<FRSecurityId, char>>();
  expectStoreSizeIsMemorySize<variant<char, short>>();
  expectStoreSizeIsMemorySize<tuple<char, variant<short, char>, char>>();
  // (and these had the right size already)
  expectStoreSizeIsMemorySize<variant<int, char>>();
  expectStoreSizeIsMemorySize<variant<double, FRSecurityId>>();
}

TEST(Storage, FRegionVariantsWithSmallAlignmentRoundTrip) {
  std::string fname = mkFName();
  try {
    const size_t n = 3000; // (enough for several batches)
    auto orderAt = [](size_t i) {
      FROrder o;
      if (i % 2 == 0) {
        FRCusip x;
        x.fill(static_cast<char>('a' + i % 26));
        o.id = FRSecurityId::cusip(x);
      } else {
        FRSedol x;
        x.fill(static_cast<char>('A' + i % 26));
        o.id = FRSecurityId::sedol(x);
      }
      o.side = i % 3 == 0 ? 'B' : 'S';
      return o;
    };

    {
      fregion::writer f(fname);
      auto& s = f.series<FROrder>("orders");
      for (size_t i = 0; i < n; ++i) {
        s(orderAt(i));
      }
      f.define("last", orderAt(n - 1));
    }

    fregion::reader rf(fname);
    auto rs = rf.series<FROrder>("orders");
    FROrder o;
    size_t i = 0, wrong = 0;
    while (rs.next(&o)) {
      const FROrder x = orderAt(i++);
      wrong += (o.side == x.side && o.id == x.id) ? 0 : 1;
    }
    EXPECT_EQ(i, n);
    EXPECT_EQ(wrong, size_t(0));

    // hobbes lays the type out for itself, and has to find the same values
    cc rc;
    rc.define("f", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_EQ(rc.compileFn<size_t()>("size([() | x <- f.orders, x.side == 'B'])")(), size_t(1000));
    EXPECT_EQ(rc.compileFn<size_t()>("size([() | x <- f.orders, x.id matches |cusip=_|])")(), size_t(1500));
    EXPECT_EQ(rc.compileFn<char()>("f.last.side")(), orderAt(n - 1).side);

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, FRegion_FSeq_Write_Resume_After_Restart) {
  std::string fname = mkFName();
  try {
    // initial write transaction
    { fregion::writer w0(fname); auto& s = w0.series<int>("s"); s(1); }

    // second write transaction
    { fregion::writer w1(fname); auto& s = w1.series<int>("s"); s(2); }

    // expect to read back [1,2]
    fregion::reader r(fname);
    auto& s = r.series<int>("s");
    int x;
    EXPECT_TRUE(s.next(&x));
    EXPECT_EQ(x, 1);
    EXPECT_TRUE(s.next(&x));
    EXPECT_EQ(x, 2);

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, DArrayMemLayout) {
  EXPECT_TRUE(c().compileFn<bool()>("show([unsafeCast(\"jimmy\")::((darray char)),unsafeCast(\"chicken\")]) == \"[\\\"jimmy\\\", \\\"chicken\\\"]\"")());
}

DEFINE_VARIANT(
  MyVariant,
  (jimmy, int),
  (bob, std::string)
);

DEFINE_ENUM(
  MyColor,
  (Red),
  (Green),
  (Blue),
  (Magenta)
);

using strs = std::vector<std::string>;

DEFINE_STRUCT(
  MyStruct,
  (int,       x),
  (uint8_t,   y),
  (int128_t,  z),
  (MyColor,   c),
  (MyVariant, v),
  (strs,      f)
);

// gcc 14 false positive with ASAN enabled: assigning to a default-constructed variant
// destroys the old payload by its tag, and gcc can't tell that there is none yet
// (the same warning is turned off for the Tick variant below)
#pragma GCC diagnostic push
#if defined(__GNUC__) && !defined(__clang__)
#pragma GCC diagnostic ignored "-Wmaybe-uninitialized"
#endif
TEST(Storage, CFRegion_C2C) {
  std::string fname = mkFName();
  try {
    // write some compressed data
    {
      hobbes::fregion::cwriter w(fname);
      auto& xs = w.series<MyStruct>("xs");
      for (size_t i = 0; i < 100; ++i) {
        MyStruct s;
        s.x = i;
        s.y = i;
        s.z = i;
        s.c = static_cast<MyColor::Enum>(i%4);
        if (i%2 == 0) {
          s.v = MyVariant::jimmy(static_cast<int>(42.0*sin(i)));
        } else {
          s.v = MyVariant::bob("bob #" + str::from(i));
        }
        s.f.resize(i%10);
        for (size_t k = 0; k < s.f.size(); ++k) {
          s.f[k] = str::from(k) + " Yellowstone bears";
        }
        xs(s);
      }
    }

    // verify that it reads back in-order correctly
    {
      hobbes::fregion::creader r(fname);
      auto& xs = r.series<MyStruct>("xs");
      size_t i = 0;
      MyStruct s;
      while (xs.next(&s)) {
        EXPECT_EQ(size_t(s.x), i);
        EXPECT_EQ(s.y, uint8_t(i));
        EXPECT_EQ(s.z, int128_t(i));
        EXPECT_EQ(s.c, MyColor(static_cast<MyColor::Enum>(i%4)));
        if (i%2 == 0) {
          EXPECT_EQ(s.v, MyVariant::jimmy(static_cast<int>(42.0*sin(i))));
        } else {
          EXPECT_EQ(s.v, MyVariant::bob("bob #" + str::from(i)));
        }
        EXPECT_EQ(s.f.size(), i%10);
        for (size_t k = 0; k < s.f.size(); ++k) {
          EXPECT_EQ(s.f[k], str::from(k) + " Yellowstone bears");
        }
        ++i;
      }
    }

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

#pragma GCC diagnostic pop

TEST(Storage, CFRegion_C2H) {
  std::string fname = mkFName();
  try {
    // write some compressed data
    {
      hobbes::fregion::cwriter w(fname);
      auto& xs = w.series<MyStruct>("xs");
      for (size_t i = 0; i < 100; ++i) {
        MyStruct s;
        s.x = i;
        s.y = i;
        s.z = i;
        s.c = static_cast<MyColor::Enum>(i%4);
        if (i%2 == 0) {
          s.v = MyVariant::jimmy(static_cast<int>(42.0*sin(i)));
        } else {
          s.v = MyVariant::bob("bob #" + str::from(i));
        }
        s.f.resize(i%10);
        for (size_t k = 0; k < s.f.size(); ++k) {
          s.f[k] = str::from(k) + " Yellowstone bears";
        }
        xs(s);
      }
    }

    // verify that it reads back correctly
    hobbes::cc c;
    c.define("cdb", "inputFile::(LoadFile \"" + fname + "\" w)=>w");
    EXPECT_TRUE((c.compileFn<bool()>("let rs = [s==\"bob #\"++show(i)|{x=i,v=|bob=s|,f=fs}<-cdb.xs, size(fs)>0] in size(rs)>0 and all(id,rs)")()));

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

double isine(int x) { return sin(x); }

TEST(Storage, CFRegion_H2C) {
  std::string fname = mkFName();
  try {
    // write some compressed data
    hobbes::cc c;
    c.bind("sine", &isine);
    hobbes::ty::bytes tdef;
    hobbes::ty::encode(hobbes::ty::elimFileRefs(hobbes::fregion::store<MyStruct>::storeType()), &tdef);
    c.defineTypeAlias("MyStruct", hobbes::str::seq(), hobbes::decode(tdef));
    c.define("cdb", "writeFile(\"" + fname + "\")::(UCModel MyStruct sm _)=>(file _ {xs:(cseq MyStruct sm 100000)})");
    c.compileFn<void()>("cdb.xs <- initCSeq(cdb)")();
    c.compileFn<void()>("cseqPut(cdb.xs, [{x=i, y=ti2b(i), z=convert(i)::int128, c=unsafeCast({t=i%4}), v=if (i%2==0) then |jimmy=tl2i(truncd(42.0*sine(i)))| else |bob=\"bob #\"++show(i)|, f=[show(k)++\" Yellowstone bears\"|k<-[0..(i%10)-1]]} |i<-[0..99]])")();

    // verify that it reads back in-order correctly
    {
      hobbes::fregion::creader r(fname);
      auto& xs = r.series<MyStruct>("xs");
      size_t i = 0;
      MyStruct s;
      while (xs.next(&s)) {
        EXPECT_EQ(size_t(s.x), i);
        EXPECT_EQ(s.y, uint8_t(i));
        EXPECT_EQ(s.z, int128_t(i));
        EXPECT_EQ(s.c, MyColor(static_cast<MyColor::Enum>(i%4)));
        if (i%2 == 0) {
          EXPECT_EQ(s.v, MyVariant::jimmy(static_cast<int>(42.0*sin(i))));
        } else {
          EXPECT_EQ(s.v, MyVariant::bob("bob #" + str::from(i)));
        }
        EXPECT_EQ(s.f.size(), i%10);
        for (size_t k = 0; k < s.f.size(); ++k) {
          EXPECT_EQ(s.f[k], str::from(k) + " Yellowstone bears");
        }
        ++i;
      }
    }

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

DEFINE_STRUCT(
  ColorTest,
  (MyColor, c)
);

TEST(Storage, CSeriesRejectsEnumTagsOutsideModel) {
  std::string fname = mkFName();
  try {
    // an enum tag is compressed as a symbol of a model sized for the enum's constructors,
    // so a tag that isn't one of them has to be refused rather than written
    writer f(fname);
    series<ColorTest> cs(&c(), &f, "colors", 8, StoredSeries::Compressed);

    ColorTest ct;
    for (uint32_t i = 0; i < 4; ++i) {
      ct.c = static_cast<MyColor::Enum>(i);
      cs(ct);
    }
#if !defined(__APPLE__)
    // (not on macOS: the refusal is thrown by a runtime function that JIT-compiled
    //  code calls, and the JIT's frames can't be unwound there -- see
    //  Arrays/newArrayRefusesALengthItCannotAllocate)
    for (uint32_t tag : {4U, 200U, 256U, 0xffffffffU}) {
      ct.c = static_cast<MyColor::Enum>(tag);
      EXPECT_EXCEPTION(cs(ct));
    }
#endif
    for (uint32_t i = 0; i < 4; ++i) {
      ct.c = static_cast<MyColor::Enum>(i);
      cs(ct);
    }

    // and only the valid values are there to read back
    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_TRUE(rc.compileFn<bool()>("[(unsafeCast(c)::{t:int}).t|{c=c}<-cf.colors] == [0,1,2,3,0,1,2,3]")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// three names don't fill a whole number of bits, so the encoder nearly always
// owes something for the last few of them that it has not written yet
DEFINE_ENUM(
  TailColor,
  (Red),
  (Green),
  (Blue)
);
DEFINE_STRUCT(
  TailRow,
  (TailColor, c)
);
DEFINE_STRUCT(
  TailWideRow,
  (TailColor, c),
  (int,       x)
);

static uint32_t tailMix(uint32_t i) {
  i = (i ^ (i >> 15)) * 0x2c1b3c6dU;
  i = (i ^ (i >> 12)) * 0x297a2d39U;
  return i ^ (i >> 15);
}
static void tailRow(uint32_t i, TailRow* r) {
  r->c = static_cast<TailColor::Enum>(tailMix(i) % 3);
}
static void tailRow(uint32_t i, TailWideRow* r) {
  r->c = static_cast<TailColor::Enum>(tailMix(i) % 3);
  r->x = (tailMix(i) % 10 < 9) ? 7 : static_cast<int>(tailMix(i));
}
static bool operator==(const TailRow& a, const TailRow& b) { return a.c == b.c; }
static bool operator==(const TailWideRow& a, const TailWideRow& b) { return a.c == b.c && a.x == b.x; }

// record rows one at a time, and after each one check that everything recorded so far can be read
// out of the file, by another cc and by fregion::creader, whatever the fill of the current batch
//
// 'withWriter' is called with a function to call with the 'record' function of an open writer:
// the writer is closed and the series resumed by another one every 'resumeEvery' rows
template <typename Row, typename WithWriter>
  static void checkPartialBatches(const std::string& fname, uint32_t checkFrom, uint32_t rows, uint32_t resumeEvery, const WithWriter& withWriter) {
    hobbes::cc rc;
    const hobbes::array<Row>* (*readFrom)(long) = nullptr;

    uint32_t i = 0;
    while (i < rows) {
      withWriter([&](const std::function<void(const Row&)>& record) {
        for (uint32_t n = 0; i < rows && (i < checkFrom || n < resumeEvery); ++n) {
          Row r;
          tailRow(i++, &r);
          record(r);
          if (i <= checkFrom) {
            continue;
          }

          if (readFrom == nullptr) {
            rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
            readFrom = rc.compileFn<const hobbes::array<Row>*(long)>("i", "cf.xs[i:]");
          }
          const auto* rs = readFrom(static_cast<long>(checkFrom));
          EXPECT_EQ(rs->size, static_cast<size_t>(i - checkFrom));
          for (uint32_t k = checkFrom; k < i; ++k) {
            Row expected;
            tailRow(k, &expected);
            EXPECT_TRUE(rs->data[k - checkFrom] == expected);
          }
          hobbes::resetMemoryPool();

          hobbes::fregion::creader cr(fname);
          auto&    crs = cr.series<Row>("xs");
          uint32_t k   = 0;
          Row      actual;
          while (crs.next(&actual)) {
            Row expected;
            tailRow(k++, &expected);
            EXPECT_TRUE(actual == expected);
          }
          EXPECT_EQ(k, i);
        }
      });
    }
  }

template <typename Row>
  static void checkPartialBatchesByWriter(uint32_t batchSize, uint32_t checkFrom, uint32_t rows, uint32_t resumeEvery) {
    using Record = std::function<void(const Row&)>;

    std::string fname = mkFName();
    try {
      checkPartialBatches<Row>(fname, checkFrom, rows, resumeEvery, [&](const std::function<void(const Record&)>& use) {
        writer f(fname);
        series<Row> xs(&c(), &f, "xs", batchSize, StoredSeries::Compressed);
        use([&](const Row& r) { xs(r); });
      });
      unlink(fname.c_str());

      checkPartialBatches<Row>(fname, checkFrom, rows, resumeEvery, [&](const std::function<void(const Record&)>& use) {
        hobbes::fregion::cwriter w(fname);
        auto& xs = w.series<Row>("xs", batchSize);
        use([&](const Row& r) { xs(r); });
      });
      unlink(fname.c_str());
    } catch (...) {
      unlink(fname.c_str());
      throw;
    }
  }

TEST(Storage, CompressedPartialBatchesAreReadInFull) {
  // a few rows in a batch that never fills
  checkPartialBatchesByWriter<TailRow>(100000, 0, 100, 100);
  checkPartialBatchesByWriter<TailWideRow>(100000, 0, 50, 50);
}

TEST(Storage, CompressedPartialBatchesAreReadInFullAfterResuming) {
  // the writer is closed and the series resumed, inside of a batch and at its edges
  checkPartialBatchesByWriter<TailRow>(10, 0, 64, 1);
  checkPartialBatchesByWriter<TailRow>(1000, 0, 100, 7);
}

TEST(Storage, CompressedPartialBatchesAreReadInFullOnceModelsAdapt) {
  // a model starts to code common values in much less than a bit once it has counted enough symbols
  // (the first batch is for it to do that in, and the second is the one left partly full)
  checkPartialBatchesByWriter<TailWideRow>(16384, 16384, 16384 + 200, 50);
}

TEST(Storage, CompressedPendingBitsAreReadUpToALimit) {
  using namespace hobbes::fregion;

  std::string fname = mkFName();
  try {
    imagefile* f = openFile(fname, false);

    // the middle half of the encoder's range leaves it undecided, so each of these adds a bit that the encoder owes
    // the decoder can read them all from the stored encoder state, and knows that there is nothing after them
    for (uint32_t undecided : {0U, 1U, 17U, 1000U, crbitstream::maxPendingBits}) {
      cwbitstream w(f);
      w.initFresh(0, 0);
      w.write(3, 4, 4);
      for (uint32_t i = 0; i < undecided; ++i) { w.write(1, 3, 4); }
      EXPECT_EQ(w.buffer->roll, undecided);

      crbitstream r(f);
      r.reset(w.buffer);
      EXPECT_FALSE(r.pastEnd());
      EXPECT_EQ(r.svalue(4), arithn::code(3));
      r.shift(3, 4, 4);

      bool ok = true;
      for (uint32_t i = 0; i < undecided; ++i) { auto s = r.svalue(4); ok = !r.pastEnd() && (s == 1 || s == 2) && ok; r.shift(1, 3, 4); }
      EXPECT_TRUE(ok);
      EXPECT_EQ(r.bitsLeft(), size_t(0));
      r.getbit();
      EXPECT_TRUE(r.pastEnd());
    }

    // a batch that claims to be owed more than that isn't believed
    cwbitstream w(f);
    w.initFresh(0, 0);
    w.write(3, 4, 4);
    w.buffer->roll = crbitstream::maxPendingBits + 1;

    crbitstream r(f);
    r.reset(w.buffer);
    EXPECT_EQ(r.svalue(4), arithn::code(3));
    r.shift(3, 4, 4);
    EXPECT_EQ(r.bitsLeft(), size_t(0));

    closeFile(f);
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedPartialBatchesAreReadInFullAcrossSegments) {
  // three names take about 1.6 bits, so the first bit segment of a batch is full after about 20,600 rows
  const uint32_t from = 20500, to = 20800;

  std::string fname = mkFName();
  try {
    auto segments = [&]() {
      uint64_t seg = readBatchField<uint64_t>(fname, static_cast<long>(firstCBatchRef(fname, "xs")), offsetof(hobbes::fregion::cbatch, headBitBuffer));
      size_t   n   = 0;
      for (; seg != 0; ++n) {
        seg = readBatchField<uint64_t>(fname, static_cast<long>(seg), offsetof(hobbes::fregion::cbatchseg, nextRef));
      }
      return n;
    };
    hobbes::fregion::cwriter w(fname);
    auto& xs = w.series<TailRow>("xs", 100000);
    for (uint32_t i = 0; i < to; ++i) {
      if (i == from) { EXPECT_EQ(segments(), size_t(1)); }
      TailRow r;
      tailRow(i, &r);
      xs(r);
    }
    EXPECT_EQ(segments(), size_t(2));
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }

  checkPartialBatchesByWriter<TailRow>(100000, from, to, 100);
}

// A batch of a compressed series can hold no values: the batch a series is
// made with, until something is put in it, and the batch a writer starts when
// it fills the one before. A reader that began at such a batch, or skipped to
// it, gave one value all the same, which nothing had stored.
TEST(Storage, CompressedSeriesHaveNoElementsPastTheirEnd) {
  std::string fname = mkFName();
  try {
    hobbes::cc c;
    c.define("cdb", "writeFile(\"" + fname + "\")::(UCModel long sm _)=>(file _ {none:(cseq long sm 10), two:(cseq long sm 10), part:(cseq long sm 10)})");
    c.compileFn<void()>("do { cdb.none <- initCSeq(cdb); cdb.two <- initCSeq(cdb); cdb.part <- initCSeq(cdb); }")();
    c.compileFn<void()>("cseqPut(cdb.none, []::[long])")();
    c.compileFn<void()>("cseqPut(cdb.two, [7L*i+1L | i <- [0L..19L]])")();  // (two batches filled, and a third started)
    c.compileFn<void()>("cseqPut(cdb.part, [7L*i+1L | i <- [0L..24L]])")(); // (and one with five values in its third)

    // a series with nothing in it
    EXPECT_EQ(c.compileFn<long()>("size(cdb.none)")(), 0L);
    EXPECT_EQ(c.compileFn<long()>("length(elements(cdb.none, 0L, 5L))")(), 0L);
    EXPECT_EQ(c.compileFn<long()>("length(cdb.none[0:])")(), 0L);

    // a series that ends where a batch does
    EXPECT_EQ(c.compileFn<long()>("size(cdb.two)")(), 20L);
    EXPECT_EQ(c.compileFn<long()>("length(elements(cdb.two, 20L, 25L))")(), 0L); // (skips to the batch with no values)
    EXPECT_EQ(c.compileFn<long()>("length(elements(cdb.two, 20L, 21L))")(), 0L);
    EXPECT_EQ(c.compileFn<long()>("length(elements(cdb.two, 30L, 35L))")(), 0L); // (and past every batch)
    EXPECT_TRUE(c.compileFn<bool()>("elements(cdb.two, 18L, 25L) == [127L, 134L]")()); // (steps to it)
    EXPECT_TRUE(c.compileFn<bool()>("elements(cdb.two, 10L, 25L) == [7L*i+1L | i <- [10L..19L]]")());
    EXPECT_TRUE(c.compileFn<bool()>("elements(cdb.two, 0L, 20L) == [7L*i+1L | i <- [0L..19L]]")());
    EXPECT_TRUE(c.compileFn<bool()>("elements(cdb.two, 0L, 100L) == [7L*i+1L | i <- [0L..19L]]")());
    EXPECT_EQ(c.compileFn<long()>("element(cdb.two, 19L)")(), 134L);
#if !defined(__APPLE__) // (an exception can't pass through compiled code there)
    EXPECT_EXCEPTION(c.compileFn<long()>("element(cdb.two, 20L)")()); // (there is none to give)
#endif
    EXPECT_EQ(c.compileFn<long()>("length(cdb.two[20:25])")(), 0L);
    EXPECT_TRUE(c.compileFn<bool()>("cdb.two[0:] == [7L*i+1L | i <- [0L..19L]]")());

    // one that ends inside a batch is read as it was
    EXPECT_EQ(c.compileFn<long()>("size(cdb.part)")(), 25L);
    EXPECT_TRUE(c.compileFn<bool()>("elements(cdb.part, 20L, 30L) == [7L*i+1L | i <- [20L..24L]]")());
    EXPECT_TRUE(c.compileFn<bool()>("elements(cdb.part, 24L, 30L) == [169L]")());
    EXPECT_EQ(c.compileFn<long()>("length(elements(cdb.part, 25L, 30L))")(), 0L);
    EXPECT_TRUE(c.compileFn<bool()>("elements(cdb.part, 3L, 23L) == [7L*i+1L | i <- [3L..22L]]")());
    EXPECT_TRUE(c.compileFn<bool()>("cdb.part[0:] == [7L*i+1L | i <- [0L..24L]]")());
    EXPECT_TRUE(c.compileFn<bool()>("cdb.part[18:22] == [7L*i+1L | i <- [18L..21L]]")());

    // what is put after a batch was filled goes into the batch that was started, and is read from it
    c.compileFn<void()>("cseqPut(cdb.two, [1000L, 1001L])")();
    c.compileFn<void()>("cseqPut(cdb.none, [5L])")();
    EXPECT_EQ(c.compileFn<long()>("size(cdb.two)")(), 22L);
    EXPECT_TRUE(c.compileFn<bool()>("elements(cdb.two, 20L, 25L) == [1000L, 1001L]")());
    EXPECT_TRUE(c.compileFn<bool()>("elements(cdb.two, 18L, 25L) == [127L, 134L, 1000L, 1001L]")());
    EXPECT_TRUE(c.compileFn<bool()>("elements(cdb.none, 0L, 5L) == [5L]")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedReadersFollowAWriterInTheirBatch) {
  std::string fname = mkFName();
  try {
    // a reader takes bits ahead of the value that it's decoding, and so ahead of what the writer has put:
    // when the writer goes on, the reader has to continue from the bits that were really put there
    hobbes::fregion::cwriter w(fname);
    auto& ws = w.series<TailRow>("xs", 100000);
    uint32_t written = 0;
    auto record = [&]() { TailRow r; tailRow(written++, &r); ws(r); };
    record();

    hobbes::fregion::creader r(fname);
    auto& rs = r.series<TailRow>("xs");
    for (uint32_t k = 0; k < 50000; ++k) { // (a few segments)
      for (uint32_t n = 1 + (tailMix(k) % 3); n > 0 && written < k + 20; --n) {
        record();
      }
      if (written < k + 2) {
        record();
      }

      TailRow expected, actual;
      tailRow(k, &expected);
      EXPECT_TRUE(rs.next(&actual));
      EXPECT_TRUE(actual == expected);
    }
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedReadersKeepUpWithAConcurrentWriter) {
  // a reader takes no lock, so it can look at a batch between any two stores of the writer
  // (it can read every value that the writer has counted by then)
  const uint32_t values = 100000;
  auto value = [](uint32_t i) { return static_cast<uint8_t>(tailMix(i)); };

  for (int trial = 0; trial < 6; ++trial) {
    std::string fname = mkFName();
    std::atomic<bool>     stop{false};
    std::atomic<uint32_t> counted{0};
    std::thread           writing;
    try {
      {
        hobbes::fregion::cwriter w(fname);
        w.series<uint8_t>("xs", 1000000)(value(0));
      }
      counted = 1;
      writing = std::thread([&]() {
        try {
          hobbes::fregion::cwriter w(fname);
          auto& xs = w.series<uint8_t>("xs", 1000000);
          for (uint32_t i = 1; i < values && !stop; ++i) {
            xs(value(i));
            counted.store(i + 1, std::memory_order_release);

            // (slow enough for the readers to be looking at the end of the batch most of the time)
            for (volatile int pause = 0; pause < 100; pause = pause + 1) { }
          }
        } catch (std::exception&) {
        }
        stop = true;
      });

      // one reader stays with the writer, and others start while it's at work
      hobbes::fregion::creader follower(fname);
      auto& fs = follower.series<uint8_t>("xs");
      uint32_t k = 0;
      while (!stop || k < counted) {
        uint8_t actual = 0;
        for (uint32_t upto = counted.load(std::memory_order_acquire); k < upto; ++k) {
          EXPECT_TRUE(fs.next(&actual));
          EXPECT_EQ(actual, value(k));
        }

        uint32_t atLeast = counted.load(std::memory_order_acquire);
        hobbes::fregion::creader r(fname);
        auto&    xs = r.series<uint8_t>("xs");
        uint32_t n  = 0;
        for (; xs.next(&actual); ++n) {
          EXPECT_EQ(actual, value(n));
        }
        EXPECT_TRUE(n >= atLeast);
      }
      writing.join();
      EXPECT_EQ(k, values);
      unlink(fname.c_str());
    } catch (...) {
      stop = true;
      if (writing.joinable()) { writing.join(); }
      unlink(fname.c_str());
      throw;
    }
  }
}

// compressed variants are stored as the ID of a constructor and then its payload,
// which is put back where the variant has it. The IDs can be in any order
struct CVariantsTest {
  // |a:char, b:short|
  int32_t  narrowTag;
  union { char a; int16_t b; } narrow;
  int32_t  pad0;

  // |a:long, b:[char]|, with the IDs 1 and 0
  int32_t  pad1;
  int32_t  idsTag;
  union { int64_t a; const array<char>* b; } ids;

  // long+[char], with the IDs 1 and 0
  int32_t  sumTag;
  int32_t  pad2;
  union { int64_t a; const array<char>* b; } sum;

  // |a:(long*[char]), b:int, c:()|, with the IDs 2, 0 and 1
  int32_t  mixedTag;
  int32_t  pad3;
  union { struct { int64_t x; const array<char>* y; } a; int32_t b; } mixed;

  // |a, b, c|, with the IDs 1, 0 and 2
  int32_t  unitsTag;

  // |a:long, b:long|, with the IDs 1 and 0
  int32_t  pad4;
  int32_t  sameTag;
  int32_t  pad5;
  int64_t  same;
};

TEST(Storage, CSeriesVariantsAreReadAsWritten) {
  std::string fname = mkFName();
  try {
    const MonoTypePtr charT = primty("char"), longT = primty("long"), textT = arrayty(primty("char"));

    Variant::Members narrow, ids, sum, mixed, units, same;
    narrow.push_back(Variant::Member("a", charT, 0));
    narrow.push_back(Variant::Member("b", primty("short"), 1));
    ids.push_back(Variant::Member("a", longT, 1));
    ids.push_back(Variant::Member("b", textT, 0));
    sum.push_back(Variant::Member(".f0", longT, 1));
    sum.push_back(Variant::Member(".f1", textT, 0));
    mixed.push_back(Variant::Member("a", tuplety(list(longT, textT)), 2));
    mixed.push_back(Variant::Member("b", primty("int"), 0));
    mixed.push_back(Variant::Member("c", primty("unit"), 1));
    units.push_back(Variant::Member("a", primty("unit"), 1));
    units.push_back(Variant::Member("b", primty("unit"), 0));
    units.push_back(Variant::Member("c", primty("unit"), 2));
    same.push_back(Variant::Member("a", longT, 1));
    same.push_back(Variant::Member("b", longT, 0));

    Record::Members rms;
    rms.push_back(Record::Member("narrow", Variant::make(narrow)));
    rms.push_back(Record::Member("pad0", primty("int")));
    rms.push_back(Record::Member("ids", Variant::make(ids)));
    rms.push_back(Record::Member("sum", Variant::make(sum)));
    rms.push_back(Record::Member("mixed", Variant::make(mixed)));
    rms.push_back(Record::Member("units", Variant::make(units)));
    rms.push_back(Record::Member("same", Variant::make(same)));
    const MonoTypePtr rty(Record::make(rms));
    EXPECT_EQ(sizeOf(rty), sizeof(CVariantsTest));
    // (a record is laid out with its padding as members, so a member's offset is what's before it)
    size_t idsOffset = 0;
    for (const auto& m : is<Record>(rty)->alignedMembers()) {
      if (m.field == "ids") {
        break;
      }
      idsOffset += sizeOf(m.type);
    }
    EXPECT_EQ(idsOffset, offsetof(CVariantsTest, idsTag));

    writer f(fname);
    // (12 values are three full batches: the last few bits of a batch are only written when it's full)
    StoredSeries ss(&c(), &f, "vs", rty, 4, StoredSeries::Compressed);
    for (long i = 0; i < 12; ++i) {
      const array<char>* text = makeString("t" + str::from(i));

      CVariantsTest t;
      memset(&t, 0, sizeof(t));
      if (i % 2 == 0) {
        t.narrowTag = 0; t.narrow.a = static_cast<char>('a' + i);
        t.idsTag    = 1; t.ids.a    = i;
        t.sumTag    = 1; t.sum.a    = i;
      } else {
        t.narrowTag = 1; t.narrow.b = static_cast<int16_t>(1000 + i);
        t.idsTag    = 0; t.ids.b    = text;
        t.sumTag    = 0; t.sum.b    = text;
      }
      switch (i % 3) {
      case 0:  t.mixedTag = 2; t.mixed.a.x = i; t.mixed.a.y = text; break;
      case 1:  t.mixedTag = 0; t.mixed.b = static_cast<int32_t>(i); break;
      default: t.mixedTag = 1; break;
      }
      t.unitsTag = (i % 3 == 0) ? 1 : (i % 3 == 1) ? 0 : 2;
      t.sameTag  = (i % 2 == 0) ? 1 : 0;
      t.same     = i;
      ss.record(&t);
    }

    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    const auto shown = [&rc](const char* field) {
      return makeStdString(rc.compileFn<const array<char>*()>("concat([show(r." + std::string(field) + ")++\" \"|r<-cf.vs][:0])")());
    };
    // (the newest first)
    EXPECT_EQ(shown("narrow"), "|b=1011S| |a='k'| |b=1009S| |a='i'| |b=1007S| |a='g'| |b=1005S| |a='e'| |b=1003S| |a='c'| |b=1001S| |a='a'| ");
    EXPECT_EQ(shown("ids"), "|b=\"t11\"| |a=10| |b=\"t9\"| |a=8| |b=\"t7\"| |a=6| |b=\"t5\"| |a=4| |b=\"t3\"| |a=2| |b=\"t1\"| |a=0| ");
    EXPECT_EQ(shown("sum"), "|1=\"t11\"| |0=10| |1=\"t9\"| |0=8| |1=\"t7\"| |0=6| |1=\"t5\"| |0=4| |1=\"t3\"| |0=2| |1=\"t1\"| |0=0| ");
    EXPECT_EQ(shown("mixed"), "|c| |b=10| |a=(9, \"t9\")| |c| |b=7| |a=(6, \"t6\")| |c| |b=4| |a=(3, \"t3\")| |c| |b=1| |a=(0, \"t0\")| ");
    EXPECT_EQ(shown("units"), "|c| |b| |a| |c| |b| |a| |c| |b| |a| |c| |b| |a| ");
    EXPECT_EQ(shown("same"), "|b=11| |a=10| |b=9| |a=8| |b=7| |a=6| |b=5| |a=4| |b=3| |a=2| |b=1| |a=0| ");
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CSeriesVariantsThatCantBeWrittenAreRefused) {
  // the model of a constructor's ID has a symbol for each of 0 to n-1, and no more than a byte does
  std::string fname = mkFName();
  try {
    writer f(fname);
    const MonoTypePtr unit = primty("unit"), longT = primty("long");
    const auto refused = [&](const std::string& name, const Variant::Members& ms, const std::string& why) {
      const MonoTypePtr t(Record::make(list(Record::Member("x", arrayty(primty("named", MonoTypePtr(Variant::make(ms))))))));
      EXPECT_EXCEPTION_MSG(StoredSeries(&c(), &f, name, t, 100, StoredSeries::Compressed), std::exception, why);
    };
    refused("gap",  {Variant::Member("a", longT, 0), Variant::Member("b", primty("int"), 2)}, "('b') has the ID 2");
    refused("gapu", {Variant::Member("a", unit, 7), Variant::Member("b", unit, 0)}, "('a') has the ID 7");

    Variant::Members many;
    for (unsigned int i = 0; i < 257; ++i) {
      many.push_back(Variant::Member("c" + str::from(i), unit, i));
    }
    refused("many", many, "more than 256 constructors");
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CSeriesWithoutAModelLeavesOthersUsable) {
  std::string fname = mkFName();
  try {
    writer f(fname);
    hobbes::cc lc;

    // a model is found for [char], and then the record is refused for its size
    Record::Members fs;
    for (size_t i = 0; i < 4400; ++i) {
      fs.push_back(Record::Member("f" + str::from(i), primty("byte")));
    }
    const MonoTypePtr textT = arrayty(primty("char"));
    const MonoTypePtr bad(Record::make(list(Record::Member("s", textT), Record::Member("bad", primty("big", MonoTypePtr(Record::make(fs)))))));
    EXPECT_EXCEPTION_MSG(StoredSeries(&lc, &f, "bad", bad, 100, StoredSeries::Compressed), std::exception, "instance resolution for UCModel");

    // the functions for [char] are there for the next type that has one
    StoredSeries ss(&lc, &f, "good", MonoTypePtr(Record::make(list(Record::Member("msg", textT), Record::Member("n", primty("int"))))), 100, StoredSeries::Compressed);
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CSeriesFindsThereIsNoModelSoon) {
  // (each of these levels and fields multiplied the time by 2 to 30, so this is in effect a test that it ends)
  std::string fname = mkFName();
  try {
    writer f(fname);
    const MonoTypePtr none = TString::make("x"), intT = primty("int");
    MonoTypePtr records = none, variants = none, names = none, arrays = none;
    Record::Members wide;
    for (unsigned int i = 0; i < 8; ++i) {
      const std::string n = str::from(i);
      records  = MonoTypePtr(Record::make({Record::Member("a", records), Record::Member("b", intT)}));
      variants = MonoTypePtr(Variant::make({Variant::Member("a", intT, 0), Variant::Member("b", variants, 1)}));
      names    = primty(("named" + n).c_str(), names);
      arrays   = arrayty(arrays);
      wide.push_back(Record::Member("f" + n, intT));
    }
    wide.push_back(Record::Member("bad", none));

    size_t n = 0;
    for (const auto& t : {records, variants, names, arrays, MonoTypePtr(Record::make(wide))}) {
      const MonoTypePtr r(Record::make({Record::Member("x", t)}));
      EXPECT_EXCEPTION_MSG(StoredSeries(&c(), &f, "s" + str::from(n++), r, 100, StoredSeries::Compressed), std::exception, "Cannot determine compression model type");
    }
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CompressedVoidHasNoSymbolModel) {
  // void doesn't count as an enumeration without constructors: there are no frequencies
  // in its stored model, so a symbol table must never be set up from it
  EXPECT_EQ(c().compileFn<long()>("lowerLong::(UCMEnumLen |only| n, LowerLong n)=>long")(), 1L);
  EXPECT_EXCEPTION(c().compileFn<long()>("lowerLong::(UCMEnumLen void n, LowerLong n)=>long"));
  EXPECT_EQ(c().compileFn<long()>("sizeOf::(UCModel void sm _, SizeOf sm _)=>_")(), 4L);
  EXPECT_EQ(c().compileFn<long()>("sizeOf::(UCModel void _ dm, SizeOf dm _)=>_")(), 0L);

  // types that have void somewhere inside can still be written and read back
  std::string fname = mkFName();
  try {
    {
      hobbes::cc wc;
      wc.define("cdb", "writeFile(\"" + fname + "\")::(UCModel |x:void,y:int| vsm _, UCModel [void] asm _)=>(file _ {vs:(cseq |x:void,y:int| vsm 100), as:(cseq [void] asm 100)})");
      wc.compileFn<void()>("do { cdb.vs <- initCSeq(cdb); cdb.as <- initCSeq(cdb); cseqPut(cdb.vs, [|y=3|, |y=7|]); cseqPut(cdb.as, [[], []]); }")();
    }

    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_TRUE(rc.compileFn<bool()>("[y | |y=y| <- cf.vs[0:]] == [3, 7]")());
    EXPECT_TRUE(rc.compileFn<bool()>("[length(x) | x <- cf.as[0:]] == [0L, 0L]")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// disable inotify tests due to travis-ci/docker bug that breaks it
// this code does actually work on Linux outside of travis-ci
#ifndef BUILD_LINUX
TEST(Storage, FRegion_CPPAPI_BlockingRead) {
  std::string fname = mkFName();
  try {
    hobbes::fregion::writer w(fname);
    auto& wws = w.series<int>("ws");

    hobbes::fregion::reader r(fname);
    auto& rws = r.series<int>("ws");
    int x;

    // initially we don't expect to read any values
    EXPECT_EQ(rws.next(&x), false);

    // but if we spawn a thread to write a few values, then the reader should be able to block to read them
    std::thread([&]() { sleep(2); wws(42); w.signal(); }).detach();

    EXPECT_EQ(rws.next(&x, 30000), true);
    EXPECT_EQ(x, 42);

    // start a fresh reader, verify the same blocking read behavior with a new value after reading the previous one
    hobbes::fregion::reader nr(fname);
    auto& nrws = nr.series<int>("ws");

    EXPECT_EQ(nrws.next(&x), true);
    EXPECT_EQ(x, 42);

    std::thread([&]() { sleep(2); wws(8675309); w.signal(); }).detach();

    EXPECT_EQ(rws.next(&x, 30000), true);
    EXPECT_EQ(x, 8675309);

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}
#endif

DEFINE_STRUCT(
  CFTypeTest,
  (datetimeT, t)
);

TEST(Storage, CFRegion_CTypes) {
  std::string fname = mkFName();
  try {
    auto t = hobbes::now();

    // write some compressed data
    {
      hobbes::fregion::cwriter w(fname);
      auto& xs = w.series<CFTypeTest>("cts");
      for (size_t i = 0; i < 100; ++i) {
        CFTypeTest s;
        s.t = t;
        xs(s);
      }
    }

    // verify that it reads back correctly
    {
      hobbes::fregion::creader r(fname);
      auto& xs = r.series<CFTypeTest>("cts");
      CFTypeTest s;
      while (xs.next(&s)) {
        EXPECT_TRUE(s.t.value == t.value);
      }
    }

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// the arithmetic encoder can owe more bits (its 'roll') than a bit segment holds
TEST(Storage, CFRegion_RollAcrossSegments) {
  using namespace hobbes::fregion;

  std::string fname = mkFName();
  try {
    imagefile* f = openFile(fname, false);

    // write a 1 and a run of 0s, then a 0 and a run of 1s, for runs that end at, before and past a segment boundary
    const uint32_t rolls[] = { csegm::maxBits - 1, 100, csegm::maxBits + 100, 3 * csegm::maxBits, 5 * csegm::maxBits / 2 };

    cwbitstream w(f);
    w.initFresh(0, 0);
    for (uint32_t roll : rolls) {
      w.put1roll(roll);
      EXPECT_TRUE(w.buffer->bitIndex < csegm::maxBits);
      w.put0roll(roll);
      EXPECT_TRUE(w.buffer->bitIndex < csegm::maxBits);
    }

    // verify that the same bits read back
    crbitstream r(f);
    r.seg      = reinterpret_cast<const cbatchseg*>(mapFileData(f, w.buffer->headBitBuffer, sizeof(cbatchseg)));
    r.bitIndex = 0;

    bool ok = true;
    for (uint32_t roll : rolls) {
      ok = r.getbit() && ok;
      for (uint32_t i = 0; i < roll; ++i) { ok = !r.getbit() && ok; }
      ok = !r.getbit() && ok;
      for (uint32_t i = 0; i < roll; ++i) { ok = r.getbit() && ok; }
    }
    EXPECT_TRUE(ok);

    // now through the encoder: the middle half of its range leaves it undecided, so each one adds a bit to the roll
    // until the top quarter decides for a 1 (then 0s), or the bottom quarter for a 0 (then 1s)
    const uint32_t undecided = 70000;

    cwbitstream cw(f);
    cw.initFresh(0, 0);
    for (uint32_t i = 0; i < undecided; ++i) { cw.write(1, 3, 4); }
    EXPECT_EQ(cw.buffer->roll, undecided);
    cw.write(3, 4, 4);
    for (uint32_t i = 0; i < undecided; ++i) { cw.write(1, 3, 4); }
    cw.write(0, 1, 4);
    cw.flush();
    EXPECT_TRUE(cw.buffer->bitIndex < csegm::maxBits);

    // verify that the same symbols decode
    crbitstream cr(f);
    cr.reset(cw.buffer);

    ok = true;
    for (uint32_t i = 0; i < undecided; ++i) { auto s = cr.svalue(4); ok = (s == 1 || s == 2) && ok; cr.shift(1, 3, 4); }
    EXPECT_TRUE(ok);
    EXPECT_EQ(cr.svalue(4), arithn::code(3));
    cr.shift(3, 4, 4);
    for (uint32_t i = 0; i < undecided; ++i) { auto s = cr.svalue(4); ok = (s == 1 || s == 2) && ok; cr.shift(1, 3, 4); }
    EXPECT_TRUE(ok);
    EXPECT_EQ(cr.svalue(4), arithn::code(0));

    closeFile(f);
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

using CFLongPair  = std::pair<int64_t, int64_t>;
using CFNamedPair = std::pair<std::string, int>;
using CFLongPairs = std::vector<CFLongPair>;
using CFIntOrPair = hobbes::variant<int, CFLongPair>;

DEFINE_STRUCT(
  CFPairTest,
  (int,         id),
  (CFLongPair,  span),
  (CFNamedPair, name),
  (CFLongPairs, spans),
  (CFIntOrPair, alt)
);

TEST(Storage, CFRegion_Pairs) {
  std::string fname = mkFName();
  try {
    // write some compressed data with pairs as a field, a sequence element and a variant case
    {
      hobbes::fregion::cwriter w(fname);
      auto& xs = w.series<CFPairTest>("xs");
      for (int i = 0; i < 100; ++i) {
        CFPairTest s;
        s.id   = i;
        s.span = CFLongPair(i, 2*i);
        s.name = CFNamedPair("pair #" + str::from(i), 3*i);
        s.spans.resize(i%5, CFLongPair(4*i, 5*i));
        if (i%2 == 0) {
          s.alt = CFIntOrPair(i);
        } else {
          s.alt = CFIntOrPair(CFLongPair(6*i, 7*i));
        }
        xs(s);
      }
    }

    // verify that it reads back in-order correctly
    {
      hobbes::fregion::creader r(fname);
      auto& xs = r.series<CFPairTest>("xs");
      int i = 0;
      CFPairTest s;
      while (xs.next(&s)) {
        EXPECT_EQ(s.id, i);
        EXPECT_TRUE(s.span == CFLongPair(i, 2*i));
        EXPECT_TRUE(s.name == CFNamedPair("pair #" + str::from(i), 3*i));
        EXPECT_TRUE(s.spans == CFLongPairs(i%5, CFLongPair(4*i, 5*i)));
        if (i%2 == 0) {
          EXPECT_TRUE(s.alt.get<int>() != nullptr && *s.alt.get<int>() == i);
        } else {
          EXPECT_TRUE(s.alt.get<CFLongPair>() != nullptr && *s.alt.get<CFLongPair>() == CFLongPair(6*i, 7*i));
        }
        ++i;
      }
      EXPECT_EQ(i, 100);
    }

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// while one of these is alive, the file can't get any new space: every
// allocation in it fails the way it does when the disk is full
// (the file's descriptor is swapped for a read-only one so that growing the
//  file fails, and its free pages are hidden so that nothing fits without
//  growing it; both come back unchanged afterwards)
struct NoSpaceLeftIn {
  hobbes::fregion::imagefile* f;
  int                         fd;
  hobbes::fregion::ptyorder   freespace;

  NoSpaceLeftIn(hobbes::fregion::imagefile* f) : f(f), fd(f->fd) {
    this->f->freespace.swap(this->freespace);
    this->f->fd = open(f->path.c_str(), O_RDONLY);
  }
  ~NoSpaceLeftIn() {
    if (this->f->fd >= 0) { close(this->f->fd); }
    this->f->fd = this->fd;
    this->f->freespace.swap(this->freespace);
  }
};

// a compressed series stores its bits in a list of page-sized segments and
// starts the next one as soon as the current one is full. If that fails (no
// space left), the full segment is still the current one, and a writer that
// outlives the error used to store its next bits behind that segment
TEST(Storage, CFRegion_FailedSegmentSwitchStaysInSegment) {
  using namespace hobbes::fregion;

  std::string fname = mkFName();
  imagefile* f = nullptr;
  try {
    f = openFile(fname, false);

    cwbitstream w(f);
    uint64_t root = w.initFresh(0, 0);

    size_t put = 0, accepted = 0;
    {
      NoSpaceLeftIn full(f);

      // whole bytes, so that the last one fills the segment exactly
      try {
        while (put < 2 * csegm::bitsLen) { ++put; w.putbits(0xFF, 8); }
      } catch (std::exception&) {
      }

      // (without the check, these few bytes land in the segment's link to the next one)
      for (size_t i = 0; i < sizeof(uint64_t); ++i) {
        try { w.putbits(0xFF, 8); ++accepted; } catch (std::exception&) { }
      }
    }
    EXPECT_EQ(put, size_t(csegm::bitsLen));
    EXPECT_EQ(accepted, size_t(0));

    // the writer is left at the end of its full segment, and a writer that
    // opens the series later (as after a restart) has to be able to go on from there
    EXPECT_EQ(w.buffer->bitIndex, uint32_t(csegm::maxBits));
    cwbitstream w2(f);
    w2.initFromRoot(root, 0);
    EXPECT_EQ(w2.buffer->bitIndex, uint32_t(csegm::maxBits));

    // with space to be had again, so is the next segment
    const size_t more = 100;
    for (size_t i = 0; i < more; ++i) { w2.putbits(0xA5, 8); }
    EXPECT_EQ(w2.buffer->bitIndex, uint32_t(8 * more));

    // a position past the end of the segment is still not one to write from
    w2.buffer->bitIndex = csegm::maxBits + 1;
    {
      cwbitstream w3(f);
      EXPECT_EXCEPTION(w3.initFromRoot(root, 0));
    }
    w2.buffer->bitIndex = 8 * more;

    // and the bits read back across the two segments
    crbitstream r(f);
    r.seg      = reinterpret_cast<const cbatchseg*>(mapFileData(f, w.buffer->headBitBuffer, sizeof(cbatchseg)));
    r.bitIndex = 0;

    bool ok = true;
    for (size_t i = 0; i < 8 * put; ++i) { ok = r.getbit() && ok; }
    for (size_t i = 0; i < more; ++i) {
      for (size_t b = 0; b < 8; ++b) { ok = (r.getbit() == (((0xA5 >> b) & 1) != 0)) && ok; }
    }
    EXPECT_TRUE(ok);

    closeFile(f);
    unlink(fname.c_str());
  } catch (...) {
    if (f != nullptr) { closeFile(f); }
    unlink(fname.c_str());
    throw;
  }
}

// A writer that goes on from a stored series clears what follows the stored
// position in the last segment of the last batch, and then writes there. The
// batch and its segments are found by offsets stored in the file, and one of
// those that is not where a batch or a segment can be (0, as a link that was
// never set is, or anywhere else outside the file's data) is refused before
// anything is stored. So is a node that is neither empty nor a batch's.
TEST(Storage, CFRegion_WriterRefusesLinksOutsideTheFilesData) {
  using namespace hobbes::fregion;

  std::string fname = mkFName();
  imagefile* f = nullptr;
  try {
    f = openFile(fname, false);

    uint64_t root = 0;
    {
      cwbitstream w(f);
      root = w.initFresh(0, 0);
      // (enough for a second segment)
      for (size_t i = 0; i < csegm::bitsLen + 100; ++i) { w.putbits(0x5A, 8); }
    }
    auto* node  = reinterpret_cast<size_t*>(mapFileData(f, root, 3 * sizeof(size_t)));
    EXPECT_EQ(node[0], size_t(1));
    auto* batch = reinterpret_cast<cbatch*>(mapFileData(f, node[1], sizeof(cbatch)));
    auto* next  = reinterpret_cast<size_t*>(mapFileData(f, node[2], 3 * sizeof(size_t)));
    auto* head  = reinterpret_cast<cbatchseg*>(mapFileData(f, batch->headBitBuffer, sizeof(cbatchseg)));
    EXPECT_EQ(next[0], size_t(0));
    EXPECT_TRUE(head->nextRef != 0);
    auto* tail  = reinterpret_cast<cbatchseg*>(mapFileData(f, head->nextRef, sizeof(cbatchseg)));
    EXPECT_EQ(tail->nextRef, uint64_t(0));

    const auto fileBytes = [&fname]() {
      std::ifstream in(fname, std::ios::binary);
      return std::string((std::istreambuf_iterator<char>(in)), std::istreambuf_iterator<char>());
    };
    // with 'word' set to 'value', a writer refuses the series and stores nothing
    const auto refusedWith = [&](uint64_t* word, uint64_t value) {
      const uint64_t was = *word;
      *word = value;
      const std::string before = fileBytes();
      bool refused = false;
      try {
        cwbitstream w(f);
        w.initFromRoot(root, 0);
      } catch (std::exception&) {
        refused = true;
      }
      const bool unchanged = fileBytes() == before;
      *word = was;
      return refused && unchanged;
    };
    auto* nodeWords = reinterpret_cast<uint64_t*>(node);
    auto* nextWords = reinterpret_cast<uint64_t*>(next);

    // the head of the batch's segments, and the link from one to the next:
    // the file's header, a place in its first page, the batch's own node,
    // past the end and not aligned
    for (uint64_t* link : {&batch->headBitBuffer, &head->nextRef}) {
      if (link != &head->nextRef) { // (a link of 0 from a segment says that it is the last)
        EXPECT_TRUE(refusedWith(link, 0));
      }
      EXPECT_TRUE(refusedWith(link, 8));
      EXPECT_TRUE(refusedWith(link, sizeof(size_t) * (f->file_size / sizeof(size_t))));
      EXPECT_TRUE(refusedWith(link, f->file_size + 4096));
      EXPECT_TRUE(refusedWith(link, *link + 1));
    }
    // the batch itself
    EXPECT_TRUE(refusedWith(&nodeWords[1], 0));
    EXPECT_TRUE(refusedWith(&nodeWords[1], 8));
    EXPECT_TRUE(refusedWith(&nodeWords[1], f->file_size + 4096));
    // a node that is neither empty nor a batch's: the first, and the one after the last batch's
    EXPECT_TRUE(refusedWith(&nodeWords[0], 2));
    EXPECT_TRUE(refusedWith(&nodeWords[0], static_cast<uint64_t>(-1)));
    EXPECT_TRUE(refusedWith(&nextWords[0], 2));

    // the series as it was stored is one to go on from, and what is put then reads back after what was there
    const uint32_t stored = batch->bitIndex;
    {
      cwbitstream w(f);
      w.initFromRoot(root, 0);
      for (size_t i = 0; i < 100; ++i) { w.putbits(0xA5, 8); }
    }
    EXPECT_EQ(batch->bitIndex, stored + 800);

    crbitstream r(f);
    r.seg      = head;
    r.bitIndex = 0;
    bool ok = true;
    for (size_t i = 0; i < csegm::bitsLen + 100; ++i) {
      for (size_t b = 0; b < 8; ++b) { ok = (r.getbit() == (((0x5A >> b) & 1) != 0)) && ok; }
    }
    for (size_t i = 0; i < 100; ++i) {
      for (size_t b = 0; b < 8; ++b) { ok = (r.getbit() == (((0xA5 >> b) & 1) != 0)) && ok; }
    }
    EXPECT_TRUE(ok);

    closeFile(f);
    unlink(fname.c_str());
  } catch (...) {
    if (f != nullptr) { closeFile(f); }
    unlink(fname.c_str());
    throw;
  }
}

// and a file of compressed series that is opened again to be written to goes
// on from what it has: across the end of a batch, and of a segment
TEST(Storage, CompressedSeriesGoOnWhenTheirFileIsOpenedAgain) {
  std::string fname = mkFName();
  try {
    const std::string def = "writeFile(\"" + fname + "\")::(UCModel long sm _)=>(file _ {xs:(cseq long sm 100)})";
    {
      hobbes::cc wc;
      wc.define("cdb", def);
      wc.compileFn<void()>("cdb.xs <- initCSeq(cdb)")();
      wc.compileFn<void()>("cseqPut(cdb.xs, [7L*i | i <- [0L..49L]])")();
    }
    {
      hobbes::cc wc;
      wc.define("cdb", def);
      wc.compileFn<void()>("cseqPut(cdb.xs, [7L*i | i <- [50L..119L]])")();
    }
    {
      hobbes::cc wc;
      wc.define("cdb", def);
      wc.compileFn<void()>("cseqPut(cdb.xs, [i*i*i | i <- [120L..9999L]])")();
    }

    hobbes::cc rc;
    rc.define("cf", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_EQ(rc.compileFn<long()>("size(cf.xs)")(), 10000L);
    EXPECT_TRUE(rc.compileFn<bool()>("cf.xs[0:] == [7L*i | i <- [0L..119L]] ++ [i*i*i | i <- [120L..9999L]]")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }

  // A series that was declared and never made (with initCSeq) is at no place
  // in its file. It is not one to write to, and the file stays as it was.
  std::string unmade = mkFName();
  try {
    hobbes::cc wc;
    wc.define("cdb", "writeFile(\"" + unmade + "\")::(UCModel long sm _)=>(file _ {xs:(cseq long sm 100)})");
    const auto fileBytes = [&unmade]() {
      std::ifstream in(unmade, std::ios::binary);
      return std::string((std::istreambuf_iterator<char>(in)), std::istreambuf_iterator<char>());
    };
    const std::string before = fileBytes();
#if !defined(__APPLE__) // (an exception can't pass through compiled code there)
    EXPECT_EXCEPTION(wc.compileFn<void()>("cseqPut(cdb.xs, [1L, 2L, 3L])")());
#endif
    EXPECT_TRUE(fileBytes() == before);
    unlink(unmade.c_str());
  } catch (...) {
    unlink(unmade.c_str());
    throw;
  }
}

// the encoder narrows its range for each symbol, then puts the bits that the
// range has settled and shifts them out of it. If the bits can't be put, the
// stored range has to stay as it was: left narrowed but not shifted, it is not
// a range that the encoder can carry on from
TEST(Storage, CFRegion_FailedWriteKeepsEncoderState) {
  using namespace hobbes::fregion;

  std::string fname = mkFName();
  imagefile* f = nullptr;
  try {
    f = openFile(fname, false);

    cwbitstream w(f);
    w.initFresh(0, 0);

    // the top quarter of the range settles two 1 bits each time, and leaves the whole range again
    size_t wrote = 0;
    bool failed = false;
    {
      NoSpaceLeftIn full(f);
      try {
        while (wrote < csegm::maxBits) { w.write(3, 4, 4); ++wrote; }
      } catch (std::exception&) {
        failed = true;
      }

      EXPECT_TRUE(failed);
      EXPECT_EQ(w.buffer->low,  arithn::code(0));
      EXPECT_EQ(w.buffer->high, arithn::cmax);
      EXPECT_EQ(w.buffer->roll, uint32_t(0));

      // and stays that way for as long as there's no space
      EXPECT_EXCEPTION(w.write(3, 4, 4));
      EXPECT_EXCEPTION(w.write(0, 1, 4));
      EXPECT_EQ(w.buffer->low,  arithn::code(0));
      EXPECT_EQ(w.buffer->high, arithn::cmax);
      EXPECT_EQ(w.buffer->roll, uint32_t(0));

      // with none of the bits of the symbol that failed put either
      EXPECT_EQ(w.buffer->bitIndex, uint32_t(csegm::maxBits - 2));
    }

    // with space again, encoding carries on (to a new segment)
    w.write(3, 4, 4);
    EXPECT_EQ(w.buffer->bitIndex, uint32_t(0));
    w.write(3, 4, 4);
    EXPECT_EQ(w.buffer->bitIndex, uint32_t(2));
    EXPECT_EQ(w.buffer->low,  arithn::code(0));
    EXPECT_EQ(w.buffer->high, arithn::cmax);

    closeFile(f);
    unlink(fname.c_str());
  } catch (...) {
    if (f != nullptr) { closeFile(f); }
    unlink(fname.c_str());
    throw;
  }
}

// a writer that runs out of space in the middle of a batch leaves a batch that
// can be read up to the last value counted, and can go on from there later
TEST(Storage, CFRegion_FailedWriteKeepsCountedValues) {
  using namespace hobbes::fregion;
  using C = compress<uint8_t>;

  std::string fname = mkFName();
  imagefile* f = nullptr;
  try {
    f = openFile(fname, false);

    for (uint32_t trial = 0; trial < 40; ++trial) {
      // (few enough values that the model has seen all of them by the time that it's used,
      //  so that each is one symbol)
      auto value = [&](uint32_t i) { return static_cast<uint8_t>(tailMix(i + trial*100000) % (3 + 2*trial)); };

      C::PModel pm;
      C::CModel cm;
      memset(reinterpret_cast<void*>(&pm), 0, sizeof(pm));
      C::init(pm, &cm);

      cwbitstream w(f);
      w.initFresh(0, 0);
      uint32_t n = 0;
      auto record = [&]() { C::write(&w, &pm, &cm, value(n)); ++w.buffer->count; ++n; };
      while (n < 17000 || w.buffer->bitIndex + 200 >= csegm::maxBits) {
        record();
      }

      bool failed = false;
      {
        NoSpaceLeftIn full(f);
        try {
          while (n < 200000) { record(); }
        } catch (std::exception&) {
          failed = true;
        }
      }
      EXPECT_TRUE(failed);

      auto readBack = [&]() {
        C::PModel rpm;
        C::CModel rcm;
        memset(reinterpret_cast<void*>(&rpm), 0, sizeof(rpm));
        C::init(rpm, &rcm);

        crbitstream r(f);
        r.reset(w.buffer);
        bool ok = true;
        for (uint32_t i = 0; i < n && ok; ++i) {
          uint8_t x = 0;
          ok = !r.pastEnd();
          C::read(&r, &rpm, &rcm, &x);
          ok = ok && x == value(i);
        }
        return ok;
      };
      EXPECT_TRUE(readBack());
      for (int i = 0; i < 100; ++i) { record(); }
      EXPECT_TRUE(readBack());
    }

    closeFile(f);
    unlink(fname.c_str());
  } catch (...) {
    if (f != nullptr) { closeFile(f); }
    unlink(fname.c_str());
    throw;
  }
}

// a batch can be left with its last segment marked as full, which is also what
// a reader sees of a writer that is about to link the next one
TEST(Storage, CFRegion_ReadersWaitOnceForANewSegment) {
  using namespace hobbes::fregion;

  std::string fname = mkFName();
  imagefile* f = nullptr;
  try {
    f = openFile(fname, false);

    cwbitstream w(f);
    w.initFresh(0, 0);
    while (w.buffer->bitIndex < csegm::maxBits - 2) { w.write(3, 4, 4); }
    w.buffer->count    = 1;
    w.buffer->bitIndex = csegm::maxBits;

    crbitstream r(f);
    r.reset(w.buffer);
    const size_t once = crbitstream::maxWaits - crbitstream::maxYields;
    EXPECT_EQ(r.sleepsLeft, crbitstream::maxSleeps - once);

    // it waited for long enough, and doesn't wait for the same thing again
    for (int i = 0; i < 100; ++i) { r.bitLimit(true); }
    EXPECT_EQ(r.sleepsLeft, crbitstream::maxSleeps - once);

    // unless the writer goes on
    w.buffer->count = 2;
    r.bitLimit(true);
    EXPECT_EQ(r.sleepsLeft, crbitstream::maxSleeps - 2*once);

    // and it doesn't wait for any number of such batches
    for (int i = 0; i < 100; ++i) { r.reset(w.buffer); }
    EXPECT_EQ(r.sleepsLeft, size_t(0));

    // reading past the end of the last batch stays inside of its segment
    r.finish();
    for (size_t i = 0; i < 2*csegm::maxBits; ++i) { r.getbit(); }
    EXPECT_FALSE(r.getbit());
    EXPECT_EQ(r.bitIndex, uint32_t(csegm::maxBits));

    closeFile(f);
    unlink(fname.c_str());
  } catch (...) {
    if (f != nullptr) { closeFile(f); }
    unlink(fname.c_str());
    throw;
  }
}

// bits are put before the position after them is stored, so a writer that was
// stopped between the two leaves bits that the next writer must not add to
TEST(Storage, CFRegion_ResumingDropsUnpublishedBits) {
  using namespace hobbes::fregion;

  std::string fname = mkFName();
  imagefile* f = nullptr;
  try {
    f = openFile(fname, false);

    cwbitstream w(f);
    uint64_t root = w.initFresh(0, 0);
    for (int i = 0; i < 5; ++i) { w.write(3, 4, 4); }
    EXPECT_EQ(w.buffer->bitIndex, uint32_t(10));
    EXPECT_EQ(w.seg->bits[1], uint8_t(0x03));
    w.seg->bits[1] = 0xFF;
    w.seg->bits[2] = 0xFF;

    cwbitstream w2(f);
    w2.initFromRoot(root, 0);
    EXPECT_EQ(w2.seg->bits[0], uint8_t(0xFF));
    EXPECT_EQ(w2.seg->bits[1], uint8_t(0x03));
    EXPECT_EQ(w2.seg->bits[2], uint8_t(0x00));

    closeFile(f);
    unlink(fname.c_str());
  } catch (...) {
    if (f != nullptr) { closeFile(f); }
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, FRegionCArrays) {
  std::string fname = mkFName();
  try {
    hobbes::fregion::writer w(fname);

    // verify memcopyable carrays can be accessed by reference
    //   'carray (int*double) 20'
    using IandD = std::pair<int, double>;
    using XS = hobbes::carray<IandD, 20>;

    auto& xs = *w.define<XS>("xs");
    for (size_t i = 0; i < 10; ++i) {
      xs[i] = std::pair<int,double>(i,i*3.14159);
    }
    xs.size = 10;
    
    // verify that non-memcopyable can be written
    //     'carray (int * [char]@? * [int+double]@?) 20'
    using IorD = hobbes::variant<int, double>;
    using IorDs = std::vector<IorD>;
    using Y = hobbes::tuple<int, std::string, IorDs>;
    using YS = hobbes::carray<Y, 20>;

    IorDs idi; idi.push_back(IorD(100)); idi.push_back(IorD(3.14159)); idi.push_back(IorD(200));
    IorDs ddi; ddi.push_back(IorD(2.1)); ddi.push_back(IorD(4.2));     ddi.push_back(IorD(29));
    YS ys;
    ys[0] = Y(42, "cowboy", idi);
    ys[1] = Y(8675, "chicken", ddi);
    ys.size = 2;
    w.define<YS>("ys", ys);

    // expect to be able to read back the carray data from C++
    hobbes::fregion::reader r(fname);

    const auto& rxs = *r.definition<XS>("xs");
    EXPECT_EQ(rxs.size, 10UL);
    for (size_t i = 0; i < rxs.size; ++i) {
      EXPECT_EQ(rxs[i].first, static_cast<int>(i));
      EXPECT_EQ(rxs[i].second, i*3.14159);
    }

    YS rys;
    r.definition<YS>("ys", &rys);
    EXPECT_EQ(rys.size, 2UL);
    EXPECT_EQ(rys[0].at<0>(), 42);
    EXPECT_EQ(rys[0].at<1>(), "cowboy");
    EXPECT_EQ(rys[0].at<2>().size(), 3UL);
    EXPECT_TRUE(rys[0].at<2>()[0] == IorD(100));
    EXPECT_TRUE(rys[0].at<2>()[1] == IorD(3.14159));
    EXPECT_TRUE(rys[0].at<2>()[2] == IorD(200));

    EXPECT_EQ(rys[1].at<0>(), 8675);
    EXPECT_EQ(rys[1].at<1>(), "chicken");
    EXPECT_EQ(rys[1].at<2>().size(), 3UL);
    EXPECT_TRUE(rys[1].at<2>()[0] == IorD(2.1));
    EXPECT_TRUE(rys[1].at<2>()[1] == IorD(4.2));
    EXPECT_TRUE(rys[1].at<2>()[2] == IorD(29));

    // expect to be able to read back carrays from hobbes
    hobbes::cc c;
    c.define("db", "inputFile::(LoadFile \"" + fname + "\" w)=>w");

    EXPECT_TRUE(c.compileFn<bool()>("db.xs == [(i, i*3.14159) | i <- [0..9]]")());
    EXPECT_TRUE(c.compileFn<bool()>("db.ys == [(42, \"cowboy\", [|0=100|::(int+double), |1=3.14159|, |0=200|]), (8675, \"chicken\", [|1=2.1|, |1=4.2|, |0=29|])]")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// A stored array is its length followed directly by its elements: that is the
// space the writers allocate for one and where fregion.H reads and writes it.
// Compiled code used to look for the elements of an [int128] 8 bytes further
// on (see Arrays/Int128ElementsFollowTheLength), so it read such an array
// shifted and, filling one in, wrote 8 bytes past the space allocated for it
// in the file -- which is how a producer sending [int128] to 'hog -s' could
// overwrite the element count of the batch stored next to it.
TEST(Storage, Int128ArraysAreStoredBehindTheirLength) {
  // values with something in both halves, so that a shift by 8 bytes shows
  std::vector<int128_t> xs;
  for (size_t i = 1; i <= 3; ++i) {
    xs.push_back((static_cast<int128_t>(i) << 64) + static_cast<int128_t>(i));
  }
  const std::string hxs = "[18446744073709551617H, 36893488147419103234H, 55340232221128654851H]";

  std::string fname = mkFName();
  try {
    // written by C++, read by compiled code
    {
      fregion::writer w(fname);
      w.define("xs", xs);
    }
    {
      cc rc;
      rc.define("f", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
      EXPECT_TRUE(rc.compileFn<bool()>("f.xs == " + hxs)());
    }
    unlink(fname.c_str());

    // written by compiled code, read by C++
    {
      cc wc;
      wc.define("f", "writeFile(\"" + fname + "\") :: ((file _ {xs:[int128]@?}))");
      wc.compileFn<void()>("f.xs <- allocateArray(3L)")();
      wc.compileFn<void()>("do { xs = load(f.xs); ys = " + hxs + "; xs[0] <- ys[0]; xs[1] <- ys[1]; xs[2] <- ys[2]; unsafeSetLength(xs, 3L); }")();
    }
    {
      fregion::reader r(fname);
      std::vector<int128_t> rxs;
      r.definition("xs", &rxs);
      EXPECT_EQ(rxs.size(), xs.size());
      for (size_t i = 0; i < rxs.size() && i < xs.size(); ++i) {
        EXPECT_EQ(rxs[i], xs[i]);
      }
    }

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// The values of a batch in a series used to be written right behind its count,
// while the type stored for the batch puts them at their alignment. For values
// with an int128 in them compiled code looked 8 bytes past where each value was,
// and took a field from the one after it -- which is how a producer logging such
// values to 'hog -s' could have a number that it chose read as a file reference.
DEFINE_STRUCT(
  WideOrder,
  (const array<char>*, name),
  (size_t,             account),
  (int128_t,           fee)
);

DEFINE_STRUCT(
  WideFee,
  (size_t,   account),
  (int128_t, fee)
);

TEST(Storage, Int128SeriesValuesAreReadWhereTheyWereWritten) {
  // both halves of a value are set, so that being 8 bytes off is visible
  auto fee = [](size_t i) { return (static_cast<int128_t>(i) << 64) + static_cast<int128_t>(i); };
  const std::string hfee = "(convert(i)::int128)*18446744073709551617H";

  std::string fname = mkFName();
  try {
    // spread over a few batches, the last of which a second writer picks up again
    for (size_t from : {size_t(0), size_t(4)}) {
      writer w(fname);
      series<WideOrder> orders(&c(), &w, "orders", 3);
      series<WideFee>   fees(&c(), &w, "fees", 3);
      series<int128_t>  xs(&c(), &w, "xs", 3);

      for (size_t i = from; i < from + 4; ++i) {
        WideOrder o;
        o.name    = makeString("#" + str::from(i));
        o.account = i;
        o.fee     = fee(i);
        orders(o);

        WideFee f;
        f.account = i;
        f.fee     = fee(i);
        fees(f);

        xs(fee(i));
      }
    }
    {
      cc rc;
      rc.define("f", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
      auto holds = [&](const std::string& e) { return rc.compileFn<bool()>(e)(); };

      EXPECT_TRUE(holds("[(load(o.name), o.account, o.fee) | o <- f.orders][:0] == [(\"#\" ++ show(i), i, " + hfee + ") | i <- [0L..7L]]"));
      EXPECT_TRUE(holds("[o.fee | o <- f.orders, o.account > 5L][:0] == [" + hfee + " | i <- [6L..7L]]"));
      EXPECT_TRUE(holds("[i | {account=i, fee=110680464442257309702H} <- f.fees][:0] == [6L]"));
      EXPECT_TRUE(holds("[x | x <- f.xs.t][:0] == [" + hfee + " | i <- [0L..7L]]"));
      EXPECT_TRUE(holds("size(f.xs) == 8L and f.xs[0:2] == [" + hfee + " | i <- [6L..7L]]"));
      EXPECT_TRUE(holds("match unroll(load(f.fees.t)) with | |1=(b, _)| -> load(b).t.avail == 2L and load(b).t.buffer[0:1] == [{account=6L, fee=110680464442257309702H}] | _ -> false"));
    }
    {
      // fregion.H finds the same values there
      fregion::reader r(fname);
      auto& fees = r.series<WideFee>("fees");
      size_t n = 0;
      WideFee f;
      while (fees.next(&f)) {
        EXPECT_EQ(f.fee, fee(f.account));
        ++n;
      }
      EXPECT_EQ(n, size_t(8));
    }
    unlink(fname.c_str());

    // and hobbes reads what fregion.H wrote, also after a second writer went on with it
    using WideFees = carray<WideFee, 4>;
    using WideOr   = variant<int128_t, char>;
    for (size_t from : {size_t(0), size_t(4)}) {
      fregion::writer w(fname);
      auto& fees = w.series<WideFee>("fees", 3);
      auto& vs   = w.series<WideOr>("vs", 3);
      if (from == 0) {
        WideFees some;
        some.size = 2;
        for (size_t i = 0; i < 2; ++i) {
          some.data[i].account = i;
          some.data[i].fee     = fee(i);
        }
        w.define("some", some);
      }
      for (size_t i = from; i < from + 4; ++i) {
        vs(WideOr(fee(i)));

        WideFee f;
        f.account = i;
        f.fee     = fee(i);
        fees(f);
      }
    }
    {
      cc rc;
      rc.define("f", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
      // (fregion.H puts a new batch behind the ones before it, and a batch is read from its end)
      const std::string is = "[2L, 1L, 0L, 5L, 4L, 3L, 7L, 6L]";
      EXPECT_TRUE(rc.compileFn<bool()>("[x | x <- f.fees] == [{account=i, fee=" + hfee + "} | i <- " + is + "]")());
      EXPECT_TRUE(rc.compileFn<bool()>("[case v of |0:x=x, 1:_=0H| | v <- f.vs] == [" + hfee + " | i <- " + is + "]")());
      EXPECT_TRUE(rc.compileFn<bool()>("[x | x <- f.some] == [{account=i, fee=" + hfee + "} | i <- [0L..1L]]")());

      fregion::reader r(fname);
      auto& vs = r.series<WideOr>("vs");
      WideOr v;
      size_t n = 0;
      while (vs.next(&v)) {
        EXPECT_TRUE(v.get<int128_t>() != nullptr && *v.get<int128_t>() == fee(n));
        ++n;
      }
      EXPECT_EQ(n, size_t(8));
    }

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

DEFINE_STRUCT(
  Quote,
  (double, bpx),
  (size_t, bsz),
  (double, apx),
  (size_t, asz)
);

TEST(Storage, KeySeries) {
  std::string fname = mkFName();
  try {
    writer w(fname);
    keyseries<std::array<char,10>, Quote> ticks(&c(), &w, "ticks", 10000, StoredSeries::Compressed);

    std::array<char,10> bob{'b', 'o', 'b', '\0'};
    for (size_t i = 0; i < 20000; ++i) {
      Quote q;
      q.bpx = 3.14159;
      q.bsz = 20;
      q.apx = 6.282;
      q.asz = 1;
      ticks.record(bob, q);
    }

    std::array<char,10> jim{'j', 'i', 'm', '\0'};
    for (size_t i = 0; i < 20000; ++i) {
      Quote q;
      q.bpx = 4.2;
      q.bsz = 90;
      q.apx = 8.4;
      q.asz = 1;
      ticks.record(jim, q);
    }

    hobbes::cc c;
    c.define("db", "inputFile::(LoadFile \"" + fname + "\" w)=>w");
    EXPECT_TRUE(c.compileFn<bool()>("concat([[({k=k},t)|t<-v[0:10]]|(k,v)<-db.ticks])==[({k=\"bob\"},{bpx=3.14159,bsz=20,apx=6.282,asz=1})|_<-[0..9]]++[({k=\"jim\"},{bpx=4.2,bsz=90,apx=8.4,asz=1})|_<-[0..9]]")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// a skip-list node has room for maxLevels 'next' links, and each new node takes
// its level from the trailing 1 bits of a random number, so a number with all
// of its bits set asked for one link too many: the extra link landed on the key
// stored after the links, and a later insert read that key back as a link (a
// misaligned slnode under UBSan, which KeySeries hit about once in 65536 keys)
TEST(Storage, SkipListLevelFitsItsLinks) {
  // find a seed whose first random number has all of a level's bits set
  // (there is none where RAND_MAX is under 0xFFFF, but then there is no overflow either)
  unsigned int seed = 0;
  for (;; ++seed) {
    if (seed == (1u << 24)) {
      return;
    }
    srand(seed);
    if ((rand() & 0xFFFF) == 0xFFFF) {
      break;
    }
  }

  std::string fname = mkFName();
  try {
    {
      fregion::writer w(fname);
      slmap<std::array<char,10>, size_t> m("m", w);

      std::array<char,10> bob{'b', 'o', 'b', '\0'};
      std::array<char,10> jim{'j', 'i', 'm', '\0'};
      srand(seed);
      m.insert(bob, 1);
      m.insert(jim, 2);

      EXPECT_EQ(m.size(), size_t(2));
      EXPECT_TRUE(m.find(bob) && m.find(bob)->second == 1);
      EXPECT_TRUE(m.find(jim) && m.find(jim)->second == 2);
    }
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// the root of a skip list only heads the list, but its own key (zero-filled)
// used to be compared to new keys as if it were an entry: a key equal to it
// was stored in the root (found, but neither counted nor iterated), and a key
// less than it was taken for that key and overwrote its value
TEST(Storage, SkipListRootIsNotAnEntry) {
  std::string fname = mkFName();
  try {
    {
      fregion::writer w(fname);
      slmap<int64_t, int64_t> m("m", w);
      m.insert(5, 50);
      m.insert(0, 1);
      m.insert(-3, 2);
      m.insert(0, 3); // an update, not a new entry

      EXPECT_EQ(m.size(), size_t(3));
      EXPECT_TRUE(m.find(5) && m.find(5)->second == 50);
      EXPECT_TRUE(m.find(0) && m.find(0)->second == 3);
      EXPECT_TRUE(m.find(-3) && m.find(-3)->second == 2);
      EXPECT_TRUE(!m.find(-4) && !m.find(1) && !m.find(6));

      std::vector<std::pair<int64_t, int64_t>> kvs;
      for (auto i = m.begin(); i; ++i) {
        kvs.push_back(*i);
      }
      EXPECT_TRUE((kvs == std::vector<std::pair<int64_t, int64_t>>{{-3, 2}, {0, 3}, {5, 50}}));

      // a missing key equal to the root's key isn't found in the root either
      slmap<int64_t, int64_t> m5("m5", w);
      m5.insert(5, 50);
      EXPECT_TRUE(!m5.find(0) && m5.find(5) && m5.find(5)->second == 50);
    }
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// a skip list keeps its count apart from its links, so the count can claim more entries than the links reach
TEST(Storage, SkipListHasNoElementPastItsLinks) {
  std::string fname = mkFName();
  try {
    long countRef = 0;
    {
      fregion::writer w(fname);
      slmap<int64_t, int64_t> m("m", w);
      m.insert(5, 50);
      m.insert(7, 70);
      countRef = static_cast<long>(w.fileData()->bindings.at("m").offset);
    }
    patchBatchField<uint64_t>(fname, countRef, 0, 4);

    hobbes::cc rc;
    rc.define("db", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_EQ(rc.compileFn<long()>("size(db.m)")(), 4L);

    auto lookup = rc.compileFn<long(long)>("i", "match elementM(db.m, i) with | |1=(_,v)| -> v | _ -> -1L");
    EXPECT_EQ(lookup(0), 50L);
    EXPECT_EQ(lookup(1), 70L);
    EXPECT_EQ(lookup(2), -1L);
    EXPECT_EQ(lookup(4), -1L);
    EXPECT_EQ(lookup(-1), -1L);

    auto at = rc.compileFn<long(long)>("i", "element(db.m, i).1");
    EXPECT_EQ(at(1), 70L);
#if !defined(__APPLE__)
    // (compiled code can't be unwound by an exception on macOS)
    EXPECT_EXCEPTION_MSG(at(2), std::exception, "no value to read at index 2");
#endif

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// a range of a skip list is walked along its links, which end where the entries do: a range
// that goes on past them gives the entries there are, and one that is empty or starts below
// zero gives none (it used to follow the link out of the last entry, and to count down from a
// negative number of entries without reaching zero)
TEST(Storage, SkipListRangeStaysWithinItsEntries) {
  std::string fname = mkFName();
  try {
    {
      fregion::writer w(fname);
      slmap<int64_t, int64_t> m("m", w);
      m.insert(5, 50);
      m.insert(7, 70);
      m.insert(9, 90);
    }

    hobbes::cc rc;
    rc.define("db", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    auto range = rc.compileFn<long(long, long)>("i", "e", "length(elements(db.m, i, e))");
    auto sum   = rc.compileFn<long(long, long)>("i", "e", "sum(map(.1, elements(db.m, i, e)))");
    EXPECT_EQ(range(0, 3), 3L);
    EXPECT_EQ(sum(0, 3), 210L);
    EXPECT_EQ(sum(1, 2), 70L);
    EXPECT_EQ(sum(1, 3), 160L);
    EXPECT_EQ(range(0, 10), 3L);
    EXPECT_EQ(sum(2, 10), 90L);
    EXPECT_EQ(range(3, 10), 0L);
    EXPECT_EQ(range(7, 10), 0L);
    EXPECT_EQ(range(2, 2), 0L);
    EXPECT_EQ(range(2, 0), 0L);
    EXPECT_EQ(range(-1, 2), 0L);
    EXPECT_TRUE(rc.compileFn<bool()>("[v | (_, v) <- db.m] == [50L, 70L, 90L]")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// a stored array with a fixed capacity has a count of the elements written to it, and room
// past the count that was never written or holds what was there before: a range and an index
// are within the count (they used to be within the capacity)
TEST(Storage, CArrayIsReadWithinItsCount) {
  std::string fname = mkFName();
  try {
    {
      fregion::writer w(fname);
      using XS = hobbes::carray<int, 20>;
      auto& xs = *w.define<XS>("xs");
      for (size_t i = 0; i < 10; ++i) {
        xs[i] = 100 + static_cast<int>(i);
      }
      xs.size = 3;
    }

    hobbes::cc rc;
    rc.define("db", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    EXPECT_EQ(rc.compileFn<long()>("size(db.xs)")(), 3L);
    EXPECT_TRUE(rc.compileFn<bool()>("db.xs[0:] == [100, 101, 102]")());

    auto range = rc.compileFn<long(long, long)>("i", "e", "length(elements(db.xs, i, e))");
    EXPECT_EQ(range(0, 3), 3L);
    EXPECT_EQ(range(1, 3), 2L);
    EXPECT_EQ(range(0, 4), 0L);
    EXPECT_EQ(range(0, 10), 0L);
    EXPECT_EQ(range(3, 10), 0L);
    EXPECT_EQ(range(-1, 2), 0L);

    auto lookup = rc.compileFn<int(long)>("i", "match elementM(db.xs, i) with | |1=x| -> x | _ -> -1");
    EXPECT_EQ(lookup(2), 102);
    EXPECT_EQ(lookup(3), -1);
    EXPECT_EQ(lookup(-1), -1);

    auto at = rc.compileFn<int(long)>("i", "element(db.xs, i)");
    EXPECT_EQ(at(0), 100);
    EXPECT_EQ(at(2), 102);
#if !defined(__APPLE__)
    // (compiled code can't be unwound by an exception on macOS)
    EXPECT_EXCEPTION_MSG(at(3), std::exception, "no value to read at index 3");
    EXPECT_EXCEPTION_MSG(at(-1), std::exception, "no value to read at index -1");
#endif

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// a key that isn't ordered with itself (a NaN) has no place in a skip list:
// the search for it stops wherever it first compares, so it used to overwrite
// the value of whichever entry the search stopped at
TEST(Storage, SkipListRejectsUnorderedKeys) {
  std::string fname = mkFName();
  try {
    {
      fregion::writer w(fname);
      slmap<double, int64_t> m("m", w);
      for (int64_t i = 1; i <= 1000; ++i) {
        m.insert(static_cast<double>(i), i);
      }
      for (size_t i = 0; i < 5; ++i) {
        EXPECT_EXCEPTION(m.insert(std::numeric_limits<double>::quiet_NaN(), -1));
      }

      EXPECT_EQ(m.size(), size_t(1000));
      bool allFound = true;
      for (int64_t i = 1; i <= 1000; ++i) {
        auto e = m.find(static_cast<double>(i));
        allFound = allFound && e && e->second == i;
      }
      EXPECT_TRUE(allFound);

      // a NaN inside a pair or an array is just as unordered, though the pair or array
      // compares <= itself: (NaN,0) <= (NaN,0), since neither NaN is less than the other
      const double nan = std::numeric_limits<double>::quiet_NaN();
      slmap<std::pair<double, int64_t>, int64_t> mp("mp", w);
      slmap<std::array<double, 2>, int64_t> ma("ma", w);
      for (int64_t i = 1; i <= 1000; ++i) {
        mp.insert(std::make_pair(static_cast<double>(i), int64_t(0)), i);
        ma.insert(std::array<double, 2>{static_cast<double>(i), 0.0}, i);
      }
      EXPECT_EXCEPTION(mp.insert(std::make_pair(nan, int64_t(0)), -1));
      EXPECT_EXCEPTION(ma.insert(std::array<double, 2>{0.0, nan}, -1));

      EXPECT_EQ(mp.size(), size_t(1000));
      EXPECT_EQ(ma.size(), size_t(1000));
      bool allPairsFound = true;
      for (int64_t i = 1; i <= 1000; ++i) {
        auto ep = mp.find(std::make_pair(static_cast<double>(i), int64_t(0)));
        auto ea = ma.find(std::array<double, 2>{static_cast<double>(i), 0.0});
        allPairsFound = allPairsFound && ep && ep->second == i && ea && ea->second == i;
      }
      EXPECT_TRUE(allPairsFound);
    }
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// a keyseries keeps its keys in a skip-list map, so it can't take a NaN key either,
// and has to refuse one before it allocates a series for it (or looks it up, since
// std::map takes a NaN for the smallest key it holds)
TEST(Storage, KeySeriesRejectsUnorderedKeys) {
  std::string fname = mkFName();
  try {
    writer w(fname);
    keyseries<double, Quote> ks(&c(), &w, "ks", 10000, StoredSeries::Compressed);

    auto q = [](double px) { Quote r; r.bpx = px; r.bsz = 1; r.apx = px; r.asz = 1; return r; };
    const double nan = std::numeric_limits<double>::quiet_NaN();
    EXPECT_EXCEPTION(ks.record(nan, q(1.0)));
    ks.record(1.0, q(2.0));
    EXPECT_EXCEPTION(ks.record(nan, q(3.0)));
    ks.record(1.0, q(4.0));

    hobbes::cc c;
    c.define("db", "inputFile::(LoadFile \"" + fname + "\" w)=>w");
    EXPECT_TRUE(c.compileFn<bool()>("[(k,[x.bpx|x<-v[0:2]])|(k,v)<-db.ks]==[(1.0,[2.0,4.0])]")());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// this test was added after some analysis found a case where "torn reads" could happen
// (where a partial map is considered total for some value that we want to read, though it
// actually is not and so an attempt to read the whole value causes a crash)
//
// this test was verified to reproduce the bug

// gcc12 false positive uninitialized warning when ASAN enabled.
// upgrade c++ union to std::variant to avoid the warning.
#pragma GCC diagnostic push
#if defined(__GNUC__) && !defined(__clang__)
#pragma GCC diagnostic ignored "-Wmaybe-uninitialized"
#endif
DEFINE_VARIANT(
  Tick,
  (bob,   int),
  (frank, int),
  (steve, std::string)
);
#pragma GCC diagnostic pop

DEFINE_STRUCT(
  TTick,
  (Tick, t0),
  (Tick, t1),
  (Tick, t2)
);
TEST(Storage, AvoidTornRead) {
  std::string fname = mkFName();
  try {
    hobbes::fregion::writer f(hobbes::fregion::openFile(fname, false, HFREGION_CURRENT_FILE_FORMAT_VERSION, HFREGION_CURRENT_FILE_FORMAT_VERSION, 1));
    size_t batchsize = 1234;
    auto& s = f.series<TTick>("tticks", batchsize);
    f.recordOrdering("log", s);

    // read now
    std::ostringstream ss;

    hobbes::fregion::reader rf(hobbes::fregion::openFile(fname, true, HFREGION_CURRENT_FILE_FORMAT_VERSION, HFREGION_CURRENT_FILE_FORMAT_VERSION, 1));
    auto rlog = rf.ordering("log");
    rlog.match<TTick>("tticks", [&](const TTick& tt) {
      ss << tt << "\n";
    });

    // then dump two batches
    for (size_t i = 0; i < 2; ++i) {
      for (size_t i = 0; i < batchsize; ++i) {
        TTick tt;
        tt.t0 = Tick::bob(i);
        tt.t1 = Tick::frank(i);
        tt.t2 = Tick::bob(i);
        s(tt);
      }
    }

    // now try to read, with the torn read bug it will crash
    while (rlog.next());

    // if we get here, we are good
    EXPECT_TRUE(!ss.str().empty());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}


TEST(Storage, FRegionVariantTagIsStoredWithItsPayload) {
  // a variant's tag in a structured data file comes straight out of the
  // image. It used to be stored in the variant being read into before it was
  // checked, so one that names no constructor was left there over the old
  // payload, for the variant's destructor to dispatch on. (The variant is
  // destroyed by hand here, after its tag has been checked: destroying one
  // left with such a tag used to end the process.)
  using IorS = hobbes::variant<int, std::string>; // read constructor by constructor
  const std::string text(64, 'x');

  std::vector<uint8_t> buf(hobbes::fregion::store<IorS>::size(), 0);
  *reinterpret_cast<uint32_t*>(buf.data()) = 7;

  alignas(IorS) char mem[sizeof(IorS)];
  IorS* dst = new (mem) IorS(text);
  EXPECT_EXCEPTION(hobbes::fregion::store<IorS>::read(nullptr, buf.data(), dst));
  EXPECT_EQ(dst->unsafeTag(), uint32_t(1));
  EXPECT_TRUE(*dst->get<std::string>() == text);

  // ... while a tag that does name one replaces the payload
  *reinterpret_cast<uint32_t*>(buf.data()) = 0;
  *reinterpret_cast<int*>(buf.data() + hobbes::fregion::store<IorS>::tagOffset()) = 42;
  hobbes::fregion::store<IorS>::read(nullptr, buf.data(), dst);
  EXPECT_TRUE(dst->get<int>() != nullptr && *dst->get<int>() == 42);
  dst->~IorS();
}

TEST(Storage, FRegionVariantWithBadTagIsDestructible) {
  // a variant of plain data is read out of a file by copying its bytes, tag
  // and all. Using one whose tag names no constructor fails, but destroying
  // it must not (throwing from the destructor ended the process).
  using IorD = hobbes::variant<int, double>;

  std::vector<uint8_t> buf(sizeof(IorD), 0);
  *reinterpret_cast<uint32_t*>(buf.data()) = 7;
  {
    IorD dst;
    hobbes::fregion::store<IorD>::read(nullptr, buf.data(), &dst);
    std::ostringstream ss;
    EXPECT_EXCEPTION(ss << dst);
  }
}

TEST(Storage, FRegionCArrayRejectsOversizedLength) {
  // the carray reader must reject a stored length larger than the fixed
  // capacity N instead of copying it into x->data[N] (a file-image-driven
  // out-of-bounds write)
  using CA = hobbes::carray<double, 4>;
  std::vector<uint8_t> buf(hobbes::fregion::storeCArrayDef<double, 4>::size(), 0);
  CA dst;

  // stored length 100 >> capacity 4 must throw, not overrun
  *reinterpret_cast<size_t*>(buf.data()) = 100;
  bool threw = false;
  try { hobbes::fregion::store<CA>::read(nullptr, buf.data(), &dst); }
  catch (const std::exception&) { threw = true; }
  EXPECT_TRUE(threw);

  // a within-capacity length is still accepted
  *reinterpret_cast<size_t*>(buf.data()) = 3;
  threw = false;
  try { hobbes::fregion::store<CA>::read(nullptr, buf.data(), &dst); }
  catch (const std::exception&) { threw = true; }
  EXPECT_TRUE(!threw);
  EXPECT_EQ(dst.size, size_t(3));
}

DEFINE_STRUCT(StoredFlagged, (uint8_t, n), (bool, flag), (int64_t, v));
DEFINE_STRUCT(StoredFlaggedUnit, (uint8_t, n), (bool, flag), (hobbes::unit, u));
DEFINE_VARIANT(StoredNumOrFlag, (num, uint8_t), (flag, bool));
DEFINE_TYPE_ALIAS(StoredFlag, bool);
DEFINE_PACKED_ENUM(StoredBoolEnum, bool, (Only));
#pragma pack(push, 1)
DEFINE_STRUCT(StoredPackedFlagged, (uint8_t, n), (int64_t, v), (bool, flag));
#pragma pack(pop)

// read a T whose stored form is 'image' (followed by zeroes), and return that many bytes of the T read
template <typename T>
static std::string readStoredImage(const std::string& image) {
  std::vector<uint64_t> stored(1 + std::max(sizeof(T), hobbes::fregion::store<T>::size()) / sizeof(uint64_t), 0);
  memcpy(stored.data(), image.data(), image.size());
  struct { T x; } dst{};
  hobbes::fregion::store<T>::read(nullptr, stored.data(), &dst.x);
  return std::string(reinterpret_cast<const char*>(&dst.x), image.size());
}

TEST(Storage, FRegionBoolIsReadAsItsLowBit) {
  // a bool read from a file has to be 0 or 1, since compiled code may use it
  // as an index, and that's so both for one read on its own and for one that
  // is copied as a part of something larger
  const std::string tag0("\0\0\0\0", 4), tag1("\1\0\0\0", 4), tag7("\7\0\0\0", 4);
  const std::string len1("\1\0\0\0\0\0\0\0", 8), len2("\2\0\0\0\0\0\0\0", 8), word(8, '\x7f');

  for (int i = 0; i < 256; ++i) {
    const std::string b(1, static_cast<char>(i)), low(1, static_cast<char>(i & 1));

    EXPECT_TRUE(readStoredImage<bool>(b) == low);
    EXPECT_TRUE(readStoredImage<StoredFlag>(b) == low);
    EXPECT_TRUE(readStoredImage<StoredBoolEnum>(b) == low);
    EXPECT_TRUE(readStoredImage<bool[2]>(b + b) == low + low);
    EXPECT_TRUE(readStoredImage<StoredFlag[2]>(b + b) == low + low);
    EXPECT_TRUE(readStoredImage<StoredBoolEnum[2]>(b + b) == low + low);
    EXPECT_TRUE((readStoredImage<std::array<bool, 2>>(b + b) == low + low));
    EXPECT_TRUE((readStoredImage<hobbes::carray<bool, 2>>(len2 + b + b) == len2 + low + low));
    EXPECT_TRUE((readStoredImage<hobbes::carray<bool, 2>[1]>(len1 + b + b) == len1 + low + low));

    // (and the bytes that aren't a bool's come through as they are)
    EXPECT_TRUE(readStoredImage<StoredFlagged>(b + b) == b + low);
    EXPECT_TRUE(readStoredImage<StoredFlagged[1]>(b + b) == b + low);
    EXPECT_TRUE(readStoredImage<StoredFlaggedUnit>(b + b) == b + low);
    EXPECT_TRUE(readStoredImage<StoredPackedFlagged>(b + word + b) == b + word + low);
    EXPECT_TRUE((readStoredImage<std::pair<uint8_t, bool>>(b + b) == b + low));
    EXPECT_TRUE((readStoredImage<hobbes::tuple<bool, uint8_t>>(b + b) == low + b));
    EXPECT_TRUE((readStoredImage<hobbes::variant<uint8_t, bool>>(tag0 + b) == tag0 + b));
    EXPECT_TRUE((readStoredImage<hobbes::variant<uint8_t, bool>>(tag1 + b) == tag1 + low));
    EXPECT_TRUE((readStoredImage<hobbes::variant<uint8_t, bool>>(tag7 + b) == tag7 + b));
    EXPECT_TRUE(readStoredImage<StoredNumOrFlag>(tag1 + b) == tag1 + low);
    EXPECT_TRUE(readStoredImage<StoredNumOrFlag[1]>(tag1 + b) == tag1 + low);
  }

  // and likewise through a file, in which such a value can still be defined in place
  std::string fname = mkFName();
  try {
    {
      hobbes::fregion::writer w(fname);
      w.define<StoredFlagged>("one")->flag = true;
      reinterpret_cast<uint8_t&>(w.define<StoredFlagged>("one")->flag) = 5;

      std::vector<StoredFlagged> xs(2, StoredFlagged{});
      reinterpret_cast<uint8_t&>(xs[1].flag) = 5;
      w.define("many", xs);
      w.series<StoredFlagged>("series")(xs[1]);
    }

    hobbes::fregion::reader r(fname);
    StoredFlagged one{}, next{};
    std::vector<StoredFlagged> many;
    r.definition("one", &one);
    r.definition("many", &many);
    EXPECT_TRUE(r.series<StoredFlagged>("series").next(&next));
    EXPECT_EQ(int(reinterpret_cast<const uint8_t&>(one.flag)), 1);
    EXPECT_EQ(int(reinterpret_cast<const uint8_t&>(many.at(1).flag)), 1);
    EXPECT_EQ(int(reinterpret_cast<const uint8_t&>(next.flag)), 1);

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CArrayLengthOutsideCapacityIsRejected) {
  // hobbes reads a carray in place, so the stored length is whatever the file
  // (or the peer that logged it through hog) says: a length outside of the
  // fixed capacity must be rejected where it's read as the size of the
  // sequence, or comprehensions walk (and filters write) past the buffer
  std::string fname = mkFName();
  try {
    hobbes::fregion::writer w(fname);

    using XS = hobbes::carray<int, 8>;
    auto& over = *w.define<XS>("over");
    auto& neg  = *w.define<XS>("neg");
    auto& part = *w.define<XS>("part");
    auto& full = *w.define<XS>("full");
    for (size_t i = 0; i < 8; ++i) {
      over[i] = neg[i] = part[i] = full[i] = static_cast<int>(i + 1);
    }
    over.size = 9;
    neg.size  = static_cast<size_t>(-1);
    part.size = 3;
    full.size = 8;

    hobbes::cc c;
    c.define("db", "inputFile::(LoadFile \"" + fname + "\" w)=>w");

    // a length within the capacity is still accepted
    EXPECT_EQ(c.compileFn<long()>("size(db.part)")(), 3L);
    EXPECT_TRUE(c.compileFn<bool()>("[x | x <- db.part] == [1, 2, 3]")());
    EXPECT_TRUE(c.compileFn<bool()>("[x | x <- db.full, x > 6] == [7, 8]")());

#if !defined(__APPLE__)
    // (not on macOS: the refusal is thrown by a runtime function that JIT-compiled
    //  code calls, and the JIT's frames can't be unwound there -- see
    //  Arrays/newArrayRefusesALengthItCannotAllocate)
    // (compiled before they're run, so that it's the evaluation that is expected to throw)
    for (const char* name : {"db.over", "db.neg"}) {
      const std::string v(name);
      auto len    = c.compileFn<long()>("size(" + v + ")");
      auto map    = c.compileFn<long()>("size([x | x <- " + v + "])");
      auto filter = c.compileFn<long()>("size([x | x <- " + v + ", x > 0])");
      auto slice  = c.compileFn<long()>("size(" + v + "[0:])");
      auto lookup = c.compileFn<bool()>("elementM(" + v + ", 8L) === nothing");
      auto shown  = c.compileFn<long()>("size(show(" + v + "))");

      EXPECT_EXCEPTION_MSG(len(), std::exception, "Not a valid carray");
      EXPECT_EXCEPTION(map());
      EXPECT_EXCEPTION(filter());
      EXPECT_EXCEPTION(slice());
      EXPECT_EXCEPTION(lookup());
      EXPECT_EXCEPTION(shown());
    }
#endif

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, FRegionRejectsLengthBeyondFileSize) {
  // string and byte-vector lengths in a structured data file come straight out
  // of the image; a corrupt or crafted length larger than the file itself must
  // be rejected rather than driving an enormous allocation
  hobbes::fregion::imagefile f;
  f.path      = "synthetic";
  f.fd        = -1;
  f.file_size = 4096;

  // a length that cannot fit in the file is rejected
  bool threw = false;
  try { hobbes::fregion::ensureLengthInFile(&f, size_t(1) << 40, sizeof(char)); }
  catch (const std::exception&) { threw = true; }
  EXPECT_TRUE(threw);

  // so is one whose byte count overflows
  threw = false;
  try { hobbes::fregion::ensureLengthInFile(&f, ~size_t(0), sizeof(double)); }
  catch (const std::exception&) { threw = true; }
  EXPECT_TRUE(threw);

  // plausible lengths are still accepted, including zero
  threw = false;
  try {
    hobbes::fregion::ensureLengthInFile(&f, 0, sizeof(char));
    hobbes::fregion::ensureLengthInFile(&f, 128, sizeof(char));
    hobbes::fregion::ensureLengthInFile(&f, 4096, sizeof(char));
  } catch (const std::exception&) { threw = true; }
  EXPECT_TRUE(!threw);

  // with a real descriptor the bound is what remains from the current offset,
  // not the whole file: a length smaller than the file but larger than the
  // bytes left after it must still be rejected
  std::string tmpl = "/tmp/hobbes-fregion-len-XXXXXX";
  std::vector<char> path(tmpl.begin(), tmpl.end());
  path.push_back('\0');
  int fd = mkstemp(path.data());
  EXPECT_TRUE(fd >= 0);
  if (fd >= 0) {
    std::vector<char> zeros(4096, 0);
    EXPECT_TRUE(::write(fd, zeros.data(), zeros.size()) == 4096);

    hobbes::fregion::imagefile rf;
    rf.path      = path.data();
    rf.fd        = fd;
    rf.file_size = 4096;

    // seek near the end: only 96 bytes remain
    EXPECT_TRUE(lseek(fd, 4000, SEEK_SET) == 4000);

    threw = false;
    try { hobbes::fregion::ensureLengthInFile(&rf, 1024, sizeof(char)); }
    catch (const std::exception&) { threw = true; }
    EXPECT_TRUE(threw); // 1024 < file_size, but > the 96 bytes remaining

    threw = false;
    try { hobbes::fregion::ensureLengthInFile(&rf, 96, sizeof(char)); }
    catch (const std::exception&) { threw = true; }
    EXPECT_TRUE(!threw); // exactly what remains is fine

    close(fd);
    unlink(path.data());
  }
}

TEST(Storage, FRegionRejectsPageIndexBeyondPageTable) {
  // reading environment records walks the cursor forward and then asks the
  // page table how much of the current page is in use, to decide whether to
  // keep going. In a crafted image a record can leave the cursor past the end
  // of the table, so the derived page index has to be checked before it is
  // used to index it -- otherwise that lookup reads out of bounds, which is
  // what fuzzing the reader turns up first and by a wide margin.
  hobbes::fregion::imagefile f;
  f.path      = "synthetic";
  f.fd        = -1;
  f.page_size = 4096;
  f.file_size = 4096 * 3;
  f.pages.resize(3);

  // every page the table describes is fine, including the last
  bool threw = false;
  try {
    hobbes::fregion::ensurePageInTable(&f, 0);
    hobbes::fregion::ensurePageInTable(&f, 2);
  } catch (const std::exception&) { threw = true; }
  EXPECT_TRUE(!threw);

  // one past the end is not
  threw = false;
  try { hobbes::fregion::ensurePageInTable(&f, 3); }
  catch (const std::exception&) { threw = true; }
  EXPECT_TRUE(threw);

  // nor is a wildly out-of-range index
  threw = false;
  try { hobbes::fregion::ensurePageInTable(&f, 1u << 30); }
  catch (const std::exception&) { threw = true; }
  EXPECT_TRUE(threw);

  // a page index is 64 bits wide, so an index whose low 32 bits land inside
  // the table must still be rejected -- narrowing it to size_t first would
  // let this through wherever size_t is 32 bits
  threw = false;
  try { hobbes::fregion::ensurePageInTable(&f, hobbes::fregion::file_pageindex_t(1) << 32); }
  catch (const std::exception&) { threw = true; }
  EXPECT_TRUE(threw);

  // an empty table accepts nothing
  hobbes::fregion::imagefile e;
  e.path      = "synthetic-empty";
  e.fd        = -1;
  e.page_size = 4096;
  e.file_size = 0;

  threw = false;
  try { hobbes::fregion::ensurePageInTable(&e, 0); }
  catch (const std::exception&) { threw = true; }
  EXPECT_TRUE(threw);
}

TEST(Storage, FRegionRejectsEnvironmentRunningPastPageTable) {
  // The test above checks the bound in isolation, which leaves the thing that
  // actually mattered untested: that reading an image consults it. This one
  // opens a crafted image and drives the real path, so removing the check
  // from readEnvironmentPage fails here rather than passing quietly.
  //
  // The image describes two pages but is four pages long. Page 1 is marked as
  // an environment page whose free-byte count says it is full, while the
  // records on it are 24 bytes each and so never land on the offset that ends
  // the walk. The reader therefore keeps consuming records into page 2, which
  // the page table does not describe -- and page 2 is present in the file, so
  // the reads succeed and the only thing standing between that and an
  // out-of-bounds read of the page table is the bound being checked.
  // the smallest page the format allows, so the image stays small; the record
  // size below is what matters, not this particular value
  const auto   pageSize  = static_cast<uint16_t>(HFREGION_MIN_PAGE_SIZE);
  const size_t pageCount = 4;
  std::vector<unsigned char> img(pageSize * pageCount, 0);

  auto put16 = [&](size_t at, uint16_t v) {
    img[at]     = static_cast<unsigned char>(v & 0xFF);
    img[at + 1] = static_cast<unsigned char>((v >> 8) & 0xFF);
  };
  auto put32 = [&](size_t at, uint32_t v) {
    for (size_t i = 0; i < 4; ++i) {
      img[at + i] = static_cast<unsigned char>((v >> (8 * i)) & 0xFF);
    }
  };

  // filehead: magic, page size, format version
  put32(0, HFREGION_FILE_PREFIX_BYTES);
  put16(4, pageSize);
  put16(6, HFREGION_CURRENT_FILE_FORMAT_VERSION);

  // the page table: page 0 is the TOC page, page 1 claims to be a full
  // environment page, and the null entry ends the table at two pages
  put16(8,  static_cast<uint16_t>(hobbes::fregion::pagedata::encode(hobbes::fregion::pagetype::toc, 0)));
  put16(10, static_cast<uint16_t>(hobbes::fregion::pagedata::encode(hobbes::fregion::pagetype::environment, 0)));
  put16(12, static_cast<uint16_t>(hobbes::fregion::pagedata::encode(hobbes::fregion::pagetype::null, 0)));

  // page 1 onward stays zeroed: each environment record then decodes as an
  // offset of 0, an empty name and an empty type, consuming 24 bytes, which
  // never divides the page evenly and so never terminates the walk

  std::string tmpl = "/tmp/hobbes-fregion-envwalk-XXXXXX";
  std::vector<char> path(tmpl.begin(), tmpl.end());
  path.push_back('\0');
  int fd = mkstemp(path.data());
  EXPECT_TRUE(fd >= 0);
  if (fd >= 0) {
    EXPECT_TRUE(::write(fd, img.data(), img.size()) == static_cast<ssize_t>(img.size()));
    close(fd);

    // a malformed image must be reported, not read out of bounds
    bool threw = false;
    try {
      hobbes::fregion::reader r(path.data());
    } catch (const std::exception&) {
      threw = true;
    }
    EXPECT_TRUE(threw);

    unlink(path.data());
  }
}

TEST(Storage, FRegionRejectsUnusablePageTableLinks) {
  // the page table is a chain of TOC pages, each ending in the index of the
  // next one; that index comes out of the image, so it has to be checked
  // before it is followed
  hobbes::fregion::imagefile f;
  f.path      = "synthetic";
  f.fd        = -1;
  f.page_size = 4096;
  f.file_size = 4096 * 3;

  // page 0 is where the chain starts, so it has already been read
  std::set<hobbes::fregion::file_pageindex_t> readPages;
  readPages.insert(0);

  // any page the file actually holds and has not been read yet is fine
  bool threw = false;
  try {
    hobbes::fregion::ensureTOCPageLink(&f, 1, readPages);
    hobbes::fregion::ensureTOCPageLink(&f, 2, readPages);
  } catch (const std::exception&) { threw = true; }
  EXPECT_TRUE(!threw);

  // a page past the end of the file is not
  threw = false;
  try { hobbes::fregion::ensureTOCPageLink(&f, 3, readPages); }
  catch (const std::exception&) { threw = true; }
  EXPECT_TRUE(threw);

  // nor is one so large that the byte offset it implies would wrap
  threw = false;
  try { hobbes::fregion::ensureTOCPageLink(&f, ~hobbes::fregion::file_pageindex_t(0), readPages); }
  catch (const std::exception&) { threw = true; }
  EXPECT_TRUE(threw);

  // and neither is a page the chain has already read: that closes a cycle,
  // which the read loop has no other way to escape
  threw = false;
  try { hobbes::fregion::ensureTOCPageLink(&f, 0, readPages); }
  catch (const std::exception&) { threw = true; }
  EXPECT_TRUE(threw);
}

TEST(Storage, FRegionRejectsCyclicPageTable) {
  // As above, this drives the real path so that removing the check from
  // readPageData fails here rather than passing quietly. Reading the page
  // table stops only when it finds a null page entry, so a link that points
  // back at a page already read never stops it: the same pages are read
  // forever while the page table grows without bound. Fuzzing the reader
  // reports that as a timeout rather than as a crash.
  //
  // The image is two pages long and both are packed with non-null page
  // entries. The link at the end of page 1 names page 1, so following it
  // returns to the page it was just read from.
  const auto   pageSize  = static_cast<uint16_t>(HFREGION_MIN_PAGE_SIZE);
  const size_t pageCount = 2;
  std::vector<unsigned char> img(pageSize * pageCount, 0);

  auto put16 = [&](size_t at, uint16_t v) {
    img[at]     = static_cast<unsigned char>(v & 0xFF);
    img[at + 1] = static_cast<unsigned char>((v >> 8) & 0xFF);
  };
  auto put32 = [&](size_t at, uint32_t v) {
    for (size_t i = 0; i < 4; ++i) {
      img[at + i] = static_cast<unsigned char>((v >> (8 * i)) & 0xFF);
    }
  };
  auto put64 = [&](size_t at, uint64_t v) {
    for (size_t i = 0; i < 8; ++i) {
      img[at + i] = static_cast<unsigned char>((v >> (8 * i)) & 0xFF);
    }
  };

  // filehead: magic, page size, format version
  put32(0, HFREGION_FILE_PREFIX_BYTES);
  put16(4, pageSize);
  put16(6, HFREGION_CURRENT_FILE_FORMAT_VERSION);

  // fill both pages with data-page entries, up to the link at the end of each
  // page -- a null entry anywhere would end the read before the link is
  // reached, which is exactly what this image is built to avoid
  const auto full  = static_cast<uint16_t>(hobbes::fregion::pagedata::encode(hobbes::fregion::pagetype::data, 0));
  const size_t link0 = pageSize - sizeof(hobbes::fregion::file_pageindex_t);
  const size_t link1 = (2 * pageSize) - sizeof(hobbes::fregion::file_pageindex_t);

  for (size_t at = sizeof(hobbes::fregion::filehead); at < link0; at += sizeof(hobbes::fregion::pagedata)) {
    put16(at, full);
  }
  for (size_t at = pageSize; at < link1; at += sizeof(hobbes::fregion::pagedata)) {
    put16(at, full);
  }

  // page 0 continues on page 1, and page 1 continues on itself
  put64(link0, 1);
  put64(link1, 1);

  std::string tmpl = "/tmp/hobbes-fregion-toccycle-XXXXXX";
  std::vector<char> path(tmpl.begin(), tmpl.end());
  path.push_back('\0');
  int fd = mkstemp(path.data());
  EXPECT_TRUE(fd >= 0);
  if (fd >= 0) {
    EXPECT_TRUE(::write(fd, img.data(), img.size()) == static_cast<ssize_t>(img.size()));
    close(fd);

    // a malformed image must be reported, and reported promptly
    bool threw = false;
    try {
      hobbes::fregion::reader r(path.data());
    } catch (const std::exception&) {
      threw = true;
    }
    EXPECT_TRUE(threw);

    unlink(path.data());
  }
}

static void copyFile(const std::string& from, const std::string& to) {
  std::ifstream i(from.c_str(), std::ios::binary);
  std::ofstream o(to.c_str(),   std::ios::binary | std::ios::trunc);
  o << i.rdbuf();
}

template <typename T>
  static size_t readSeriesToEnd(const std::string& fname, const std::string& sname) {
    fregion::reader r(fname);
    auto& s = r.series<T>(sname);
    T x;
    size_t n = 0;
    while (s.next(&x)) { ++n; }
    return n;
  }

// find the byte offset of the first occurrence of a 64-bit word in a file
static size_t findWord(const std::string& fname, uint64_t w, size_t from = 0) {
  std::ifstream f(fname.c_str(), std::ios::binary);
  std::string d((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
  for (size_t o = from; o + sizeof(uint64_t) <= d.size(); o += sizeof(uint64_t)) {
    uint64_t v = 0;
    memcpy(&v, d.data() + o, sizeof(v));
    if (v == w) { return o; }
  }
  throw std::runtime_error("no such word in " + fname);
}

static uint64_t readWord(const std::string& fname, size_t off) {
  std::ifstream f(fname.c_str(), std::ios::binary);
  f.seekg(off);
  uint64_t w = 0;
  f.read(reinterpret_cast<char*>(&w), sizeof(w));
  return w;
}

static void pokeWord(const std::string& fname, size_t off, uint64_t w) {
  std::fstream f(fname.c_str(), std::ios::binary | std::ios::in | std::ios::out);
  f.seekp(off);
  f.write(reinterpret_cast<const char*>(&w), sizeof(w));
}

TEST(Storage, CorruptStoredLengthsAreRejected) {
  // a reader follows lengths and offsets read out of the file to decide what
  // to read next, and mapFileData maps whatever it is asked for (in multiples
  // of many pages), so an address past the end of the file usually sits in a
  // mapping and faults only when touched. A corrupt or crafted image must be
  // refused instead.
  std::string fname = mkFName();
  try {
    {
      fregion::writer w(fname);
      auto& s = w.series<int>("s", 4);
      for (int i = 0; i < 6; ++i) { s(100 + i); }
      auto& ss = w.series<std::string>("ss", 2);
      ss(std::string("hello"));
    }

    // as written, the series reads back in full
    {
      fregion::reader r(fname);
      auto& s = r.series<int>("s");
      int x = 0;
      size_t n = 0;
      while (s.next(&x)) { ++n; }
      EXPECT_EQ(n, size_t(6));
    }

    // a batch whose stored count is larger than the batch itself: the count
    // was only ever compared against the read index, so the reader ran off
    // the end of the batch and then out of the file
    std::string over = mkFName();
    copyFile(fname, over);
    pokeWord(over, findWord(over, 4), 5);
    EXPECT_EXCEPTION(readSeriesToEnd<int>(over, "s"));
    unlink(over.c_str());

    // the same with a count that no file could hold
    std::string huge = mkFName();
    copyFile(fname, huge);
    pokeWord(huge, findWord(huge, 4), uint64_t(1) << 32);
    EXPECT_EXCEPTION(readSeriesToEnd<int>(huge, "s"));
    unlink(huge.c_str());

    // a stored string whose length runs past the end of the file: the length
    // decided both the mapping and the copy out of it
    std::string str = mkFName();
    copyFile(fname, str);
    pokeWord(str, findWord(str, 5), uint64_t(1) << 30);
    EXPECT_EXCEPTION(readSeriesToEnd<std::string>(str, "ss"));
    unlink(str.c_str());

    // a node whose successor is itself: the walk from batch to batch followed
    // those links with nothing to stop it, so the reader spun forever
    //
    // a node is three words -- a tag, the offset of its batch, and the offset
    // of the next node -- so the nodes can be found from the first batch:
    // the word holding that batch's offset is the middle word of node 1.
    std::string cyc = mkFName();
    copyFile(fname, cyc);
    size_t batch1   = findWord(cyc, 4);                          // the count of the first full batch
    size_t node1    = findWord(cyc, batch1) - sizeof(uint64_t);  // ... named by node 1
    size_t node2    = readWord(cyc, node1 + 2*sizeof(uint64_t)); // ... whose successor is node 2
    size_t batch2   = readWord(cyc, node2 + sizeof(uint64_t));

    pokeWord(cyc, batch2, 0);      // node 2's batch is empty, so the walk moves on ...
    pokeWord(cyc, node2 + 2*sizeof(uint64_t), node2); // ... to node 2, forever
    EXPECT_EXCEPTION(readSeriesToEnd<int>(cyc, "s"));
    unlink(cyc.c_str());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// A series is read forward: a reader follows each node once. The nodes it has
// followed are counted over its whole life and held against what the file has
// room for, so links that lead back to a node already read are refused where
// the batches on the way hold values as well as where they are empty.
TEST(Storage, ASeriesReaderFollowsEachNodeOnce) {
  std::string fname = mkFName();
  try {
    {
      fregion::writer w(fname);
      auto& s = w.series<int>("s", 4);
      for (int i = 0; i < 6; ++i) { s(100 + i); }
      // (and one of many nodes)
      auto& t = w.series<int>("t", 4);
      for (int i = 0; i < 1000; ++i) { t(i); }
    }

    // a series of many nodes reads to its end, each value once
    {
      fregion::reader r(fname);
      auto& t = r.series<int>("t");
      int  x = 0;
      long n = 0, sum = 0;
      while (t.next(&x)) { ++n; sum += x; }
      EXPECT_EQ(n, 1000L);
      EXPECT_EQ(sum, 999L * 1000L / 2L);
    }

    // (the nodes of 's', found as in CorruptStoredLengthsAreRejected)
    size_t batch1 = findWord(fname, 4);
    size_t node1  = findWord(fname, batch1) - sizeof(uint64_t);
    size_t node2  = readWord(fname, node1 + 2*sizeof(uint64_t));
    EXPECT_EQ(readWord(fname, readWord(fname, node2 + sizeof(uint64_t))), uint64_t(2));

    // the second node, whose batch has two values, linked to itself
    std::string self = mkFName();
    copyFile(fname, self);
    pokeWord(self, node2 + 2*sizeof(uint64_t), node2);
    EXPECT_EXCEPTION(readSeriesToEnd<int>(self, "s"));
    unlink(self.c_str());

    // and linked back to the first node, whose batch is full
    std::string back = mkFName();
    copyFile(fname, back);
    pokeWord(back, node2 + 2*sizeof(uint64_t), node1);
    EXPECT_EXCEPTION(readSeriesToEnd<int>(back, "s"));
    unlink(back.c_str());

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, DArrayLengthIsBoundedByItsCapacity) {
  // a 'darray' (every array in a file written before version 2) is stored as
  // its capacity in bytes, then its length, then its elements. The capacity
  // decides how much is mapped but the length is what a reader goes by, so a
  // length that the capacity has no room for must be refused.
  std::string fname = mkFName();
  try {
    MonoTypePtr ety = primty("long");
    MonoTypePtr dty = darrayty(ety);
    uint64_t    off = 0, roff = 0;
    {
      writer w(fname);
      auto* xs = reinterpret_cast<array<long>*>(w.unsafeDefineDArray("xs", ety, 4));
      xs->size = 3;
      for (long i = 0; i < 4; ++i) { xs->data[i] = 101 + i; }
      off = w.unsafeLookupOffset("xs", dty);

      // and one that is only reached through a reference
      auto* ys = reinterpret_cast<array<long>*>(w.unsafeStoreDArray(sizeof(long), 4));
      ys->size = 4;
      for (long i = 0; i < 4; ++i) { ys->data[i] = 201 + i; }
      roff = w.unsafeOffsetOfVal(true, ys);
      *reinterpret_cast<uint64_t*>(w.unsafeDefine("ys", fileRefTy(dty))) = roff;
    }
    const size_t capOff = off, lenOff = off + sizeof(uint64_t);
    EXPECT_EQ(readWord(fname, capOff), uint64_t((2 + 4) * sizeof(uint64_t)));
    EXPECT_EQ(readWord(fname, roff),   uint64_t((2 + 4) * sizeof(uint64_t)));

    auto storedLength = [&]() {
      reader r(fname);
      return static_cast<long>(reinterpret_cast<array<long>*>(r.unsafeLookup("xs", dty))->size);
    };
    auto storedOffsetLength = [&]() {
      reader r(fname);
      return static_cast<long>(reinterpret_cast<array<long>*>(r.unsafeLoadStoredOffset(r.pushOffset(off, dty)))->size);
    };

    // as written, and filled to capacity, the array reads back
    EXPECT_EQ(storedLength(), 3L);
    EXPECT_EQ(storedOffsetLength(), 3L);
    pokeWord(fname, lenOff, 4);
    EXPECT_EQ(storedLength(), 4L);
    EXPECT_EQ(storedOffsetLength(), 4L);

    // one element more than was allocated
    pokeWord(fname, lenOff, 5);
    EXPECT_EXCEPTION(storedLength());
    EXPECT_EXCEPTION(storedOffsetLength());

    // a length whose product with the element size wraps
    pokeWord(fname, lenOff, (uint64_t(1) << 61) + 1);
    EXPECT_EXCEPTION(storedLength());
    EXPECT_EXCEPTION(storedOffsetLength());

    // a capacity with no room for the length at all
    pokeWord(fname, lenOff, 0);
    pokeWord(fname, capOff, sizeof(uint64_t));
    EXPECT_EXCEPTION(storedLength());
    EXPECT_EXCEPTION(storedOffsetLength());

    // and the same through the loads that compiled code makes
    pokeWord(fname, capOff, (2 + 4) * sizeof(uint64_t));
    pokeWord(fname, lenOff, 4);

    cc rc;
    rc.define("f", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
    auto sumXs = rc.compileFn<long()>("sum(darr(f.xs))");
    auto sumYs = rc.compileFn<long()>("sum(darr(load(f.ys)))");
    EXPECT_EQ(sumXs(), 101L + 102L + 103L + 104L);
    EXPECT_EQ(sumYs(), 201L + 202L + 203L + 204L);

    pokeWord(fname, lenOff, 5);
    pokeWord(fname, roff + sizeof(uint64_t), 5);
    {
      // (what 'load' of the reference calls, with the size of a long)
      reader r(fname);
      EXPECT_EXCEPTION(r.unsafeLoadDArray(roff, sizeof(long)));
      EXPECT_EXCEPTION(r.unsafeLoad(dty, roff));
    }
#if !defined(__APPLE__)
    // (on macOS an exception can't be thrown through compiled code)
    // (compiled above, so that what is refused is the load)
    EXPECT_EXCEPTION(sumXs());
    EXPECT_EXCEPTION(sumYs());
#endif

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, RecursiveArrayLengthIsChecked) {
  // a top-level variable whose type is a recursive type over an array is
  // stored as an array, so its stored length has to be checked against the
  // file just as it is for a plain array (and as it is for the same type
  // behind a file reference)
  std::string fname = mkFName();
  try {
    MonoTypePtr aty = arrayty(primty("int"));
    MonoTypePtr rty = Recursive::make("x", aty);

    uint64_t xsLoc = 0;
    {
      hobbes::writer w(fname);
      auto* xs = w.define<int>("xs", 3);
      for (int i = 0; i < 3; ++i) { xs->data[i] = i + 1; }
      xs->size = 3;
      w.unmap(xs);
      xsLoc = w.unsafeLookupOffset("xs", aty);
    }

    // as written, it reads back whichever way the array is declared
    {
      hobbes::reader r(fname);
      auto* xs = reinterpret_cast<array<int>*>(r.unsafeLoadStoredOffset(r.pushOffset(xsLoc, rty)));
      EXPECT_EQ(static_cast<long>(xs->size), 3L);
      EXPECT_EQ(xs->data[2], 3);

      // (a variable loaded as an array has no size of its own to report)
      uint64_t o = 0; size_t sz = 1;
      r.storedOffsetDetails(r.pushOffset(xsLoc, rty), &o, &sz);
      EXPECT_EQ(o, xsLoc);
      EXPECT_EQ(sz, size_t(0));

      // elements that mention the recursive type itself can still be sized
      r.pushOffset(xsLoc, Recursive::make("x", arrayty(tvar("x"))));
    }

    // a length that the file cannot hold is refused when the variable is
    // loaded, before compiled code gets to use it as the bound of the array
    pokeWord(fname, xsLoc, uint64_t(1) << 28);
    {
      hobbes::reader r(fname);
      EXPECT_EXCEPTION(r.unsafeLoadStoredOffset(r.pushOffset(xsLoc, aty)));
      EXPECT_EXCEPTION(r.unsafeLoadStoredOffset(r.pushOffset(xsLoc, rty)));
      EXPECT_EXCEPTION(r.unsafeLoadStoredOffset(r.pushOffset(xsLoc, Recursive::make("y", rty))));
    }

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, StoredCountOfSizelessElementsIsBounded) {
  // an array of units has no data behind its length, so the length can't run
  // past the end of the file -- but it is still how often every loop over the
  // array turns, and a file says for itself what its elements are. A reader
  // holds such a length to the size of the file.
  std::string fname = mkFName();
  try {
    MonoTypePtr unit = primty("unit");
    const uint64_t many = uint64_t(1) << 24;

    // the writer itself loads back what it allocates, at whatever length
    uint64_t off = 0, doff = 0;
    {
      writer w(fname);
      w.unsafeDefineArray("marks", unit, 3);
      w.unsafeDefineArray("many", unit, many);
      EXPECT_TRUE(many > w.size());
      EXPECT_EQ(*reinterpret_cast<uint64_t*>(w.unsafeLoadArray(w.unsafeLookupOffset("many", arrayty(unit)), 0)), many);

      // (and the old kind of array, which keeps its length after its capacity)
      auto* ds = reinterpret_cast<array<char>*>(w.unsafeDefineDArray("dmarks", unit, 3));
      ds->size = 3;
      doff = w.unsafeLookupOffset("dmarks", darrayty(unit));
    }

    {
      reader r(fname);
      off = r.unsafeLookupOffset("marks", arrayty(unit));
      EXPECT_EQ(*reinterpret_cast<uint64_t*>(r.unsafeLoadArray(off, 0)), uint64_t(3));
      EXPECT_EQ(*reinterpret_cast<uint64_t*>(r.unsafeLoadDArray(doff, 0)), uint64_t(3));
    }

    pokeWord(fname, off, uint64_t(1) << 60);
    pokeWord(fname, doff + sizeof(uint64_t), uint64_t(1) << 60);
    {
      reader r(fname);
      EXPECT_EXCEPTION(r.unsafeLoadArray(off, 0));
      EXPECT_EXCEPTION(r.unsafeLoadDArray(doff, 0));
    }

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, SeriesBatchSizeOverflowIsRejected) {
  // the batch size of a series is part of its type, and a reader takes it from
  // the type stored in the file. The size of a batch in bytes is a product of
  // that number, and a product that wraps describes a batch of a few bytes or
  // of none at all, whatever the count stored in it says.
  std::string fname = mkFName();
  std::string bad   = mkFName();
  try {
    const size_t batchSize = 1237;
    {
      fregion::writer w(fname);
      auto& s = w.series<int64_t>("s", batchSize);
      for (int64_t i = 0; i < 3; ++i) { s(100 + i); }
    }
    EXPECT_EQ(readSeriesToEnd<int64_t>(fname, "s"), size_t(3));

    // copy the file with another batch size wherever the stored type states it
    // (a size is encoded as its tag and then its value)
    auto withBatchSize = [&](uint64_t n) {
      std::string d;
      {
        std::ifstream f(fname.c_str(), std::ios::binary);
        d.assign((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
      }
      ty::bytes enc;
      ty::encode(ty::nat(batchSize), &enc);
      const std::string from(enc.begin(), enc.end());

      size_t sites = 0;
      for (size_t o = d.find(from); o != std::string::npos; o = d.find(from, o + from.size())) {
        memcpy(&d[o + from.size() - sizeof(n)], &n, sizeof(n));
        ++sites;
      }
      // (the size is stated for the batch and again for the series)
      EXPECT_EQ(sites, size_t(2));

      std::ofstream f(bad.c_str(), std::ios::binary | std::ios::trunc);
      f.write(d.data(), static_cast<std::streamsize>(d.size()));
    };

    // 8 + 8*(2^61-1) wraps to 0: nothing held the mapping behind the read
    // pointers, and the reader read through them after it was released
    const uint64_t wrapTo0 = (uint64_t(1) << 61) - 1;
    withBatchSize(wrapTo0);
    EXPECT_EXCEPTION_MSG(readSeriesToEnd<int64_t>(bad, "s"), std::exception, "overflows");

    // 8 + 8*2^61 wraps to 8: only the count was known to be in the file, and
    // the count was held to a batch size of 2^61
    withBatchSize(uint64_t(1) << 61);
    EXPECT_EXCEPTION_MSG(readSeriesToEnd<int64_t>(bad, "s"), std::exception, "overflows");

    // a batch size that does not wrap is still held to the size of the file
    withBatchSize(uint64_t(1) << 40);
    EXPECT_EXCEPTION(readSeriesToEnd<int64_t>(bad, "s"));

    // and a writer asked for a batch it could not lay out refuses as well
    unlink(bad.c_str());
    {
      fregion::writer w(bad);
      EXPECT_EXCEPTION_MSG(w.series<int64_t>("s", wrapTo0), std::exception, "overflows");
    }

    unlink(bad.c_str());
    unlink(fname.c_str());
  } catch (...) {
    unlink(bad.c_str());
    unlink(fname.c_str());
    throw;
  }
}

// the offset of the second node of a stored series: its binding says where
// the offset of the first node is kept, and a node is three words -- a tag,
// the offset of its batch, and the offset of the next node
static size_t secondSeriesNode(const std::string& fname, const std::string& sname) {
  size_t root = 0;
  {
    fregion::reader r(fname);
    root = r.fileData()->bindings.find(sname)->second.offset;
  }
  size_t node1 = readWord(fname, root);
  return readWord(fname, node1 + 2*sizeof(uint64_t));
}

TEST(Storage, SeriesForgetsItsBatchWhenTheNextIsRejected) {
  // a series reader releases the batch it has finished before it maps the
  // next one, and where the next one is comes out of the file. When that
  // offset was refused the reader kept its pointers into the batch it had
  // released, so a caller that handled the exception and read again -- as one
  // following a writer that is still appending would -- read unmapped memory.
  std::string fname = mkFName();
  try {
    {
      fregion::writer w(fname);
      auto& s = w.series<int64_t>("s", 3);
      for (int64_t i = 0; i < 4; ++i) { s(7001 + i); }
    }

    // put the second batch far outside of the file
    const size_t   batchRefAt = secondSeriesNode(fname, "s") + sizeof(uint64_t);
    const uint64_t batchRef   = readWord(fname, batchRefAt);
    pokeWord(fname, batchRefAt, uint64_t(1) << 40);
    {
      fregion::reader r(fname);
      auto& s = r.series<int64_t>("s");
      int64_t x = 0;
      for (int64_t i = 0; i < 3; ++i) {
        EXPECT_TRUE(s.next(&x));
        EXPECT_EQ(x, int64_t(7001 + i));
      }

      // the second batch is refused, and refused again on each later read
      for (size_t attempt = 0; attempt < 3; ++attempt) {
        EXPECT_EXCEPTION(s.next(&x));
      }

      // and read once it is where the file says (as it would be for a reader
      // that got ahead of what a writer had finished)
      pokeWord(fname, batchRefAt, batchRef);
      EXPECT_TRUE(s.next(&x));
      EXPECT_EQ(x, int64_t(7004));
      EXPECT_FALSE(s.next(&x));
    }
    unlink(fname.c_str());

    // a compressed series steps from batch to batch in the same order. The
    // reader is left with no batch, and for this reader that is the end of
    // the series.
    {
      fregion::cwriter w(fname);
      auto& s = w.series<int64_t>("s", 3);
      for (int64_t i = 0; i < 4; ++i) { s(7001 + i); }
    }

    pokeWord(fname, secondSeriesNode(fname, "s") + sizeof(uint64_t), uint64_t(1) << 40);
    {
      fregion::creader r(fname);
      auto& s = r.series<int64_t>("s");
      int64_t x = 0;
      for (int64_t i = 0; i < 3; ++i) {
        EXPECT_TRUE(s.next(&x));
        EXPECT_EQ(x, int64_t(7001 + i));
      }

      EXPECT_EXCEPTION(s.next(&x));
      for (size_t attempt = 0; attempt < 3; ++attempt) {
        EXPECT_FALSE(s.next(&x));
      }
    }

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// while one of these is alive, this process can't grow a file past the size
// that the given file has now (plus 'spare' bytes, if some are allowed) --
// which is how a full disk looks to a writer that wants to allocate pages
class NoFileGrowth {
public:
  NoFileGrowth(const std::string& fname, size_t spare = 0) {
    struct stat st;
    if (stat(fname.c_str(), &st) != 0) {
      throw std::runtime_error("can't stat " + fname);
    }
    this->oldSig = signal(SIGXFSZ, SIG_IGN);
    getrlimit(RLIMIT_FSIZE, &this->oldLimit);

    struct rlimit l = this->oldLimit;
    l.rlim_cur = static_cast<rlim_t>(st.st_size) + static_cast<rlim_t>(spare);
    setrlimit(RLIMIT_FSIZE, &l);
  }
  ~NoFileGrowth() {
    setrlimit(RLIMIT_FSIZE, &this->oldLimit);
    signal(SIGXFSZ, this->oldSig);
  }
private:
  struct rlimit oldLimit;
  void (*oldSig)(int);
};

namespace {
size_t sizeOnDisk(const std::string& path) {
  struct stat sb;
  memset(&sb, 0, sizeof(sb));
  EXPECT_EQ(::stat(path.c_str(), &sb), 0);
  return static_cast<size_t>(sb.st_size);
}

// the page table pages that the page table adds to itself to describe some new
// pages, found the slow way: by writing one entry at a time
size_t tocPagesByWritingEntries(size_t pageSize, size_t headPos, size_t newPages) {
  size_t tocPages = 0;
  size_t pending  = newPages;
  size_t rel      = headPos % pageSize;
  while (pending > 0) {
    rel += sizeof(hobbes::fregion::pagedata);
    --pending;
    if (pageSize - rel == sizeof(hobbes::fregion::file_pageindex_t)) {
      // this page is full: link to a new one, which needs an entry too
      ++tocPages;
      ++pending;
      rel = 0;
    }
  }
  return tocPages;
}
}

TEST(Storage, FRegionCountsPageTablePagesForNewPages) {
  // growing a file is all or nothing only if every page that the page table
  // will add to itself is counted before the file is grown
  using namespace hobbes::fregion;

  for (size_t pageSize : {size_t(4096), size_t(16384)}) {
    imagefile f;
    f.page_size = static_cast<uint16_t>(pageSize);

    const size_t firstSlots = (pageSize - sizeof(filehead) - sizeof(file_pageindex_t)) / sizeof(pagedata);
    const size_t pageSlots  = (pageSize - sizeof(file_pageindex_t)) / sizeof(pagedata);

    // a page table at its start, in the middle of its first page, with one
    // entry left in that page, and somewhere in a later page of the file
    const size_t heads[] = {
      sizeof(filehead) + sizeof(pagedata),
      sizeof(filehead) + (firstSlots / 2) * sizeof(pagedata),
      sizeof(filehead) + (firstSlots - 1) * sizeof(pagedata),
      (7 * pageSize),
      (7 * pageSize) + (pageSlots - 3) * sizeof(pagedata)
    };

    for (size_t head : heads) {
      f.head_toc_pos = head;
      const size_t headSlots = (pageSize - (head % pageSize) - sizeof(file_pageindex_t)) / sizeof(pagedata);

      const size_t counts[] = {
        1, 2, headSlots - 1, headSlots, headSlots + 1,
        // (the entry for the first new page table page is the one that fills the second)
        headSlots + pageSlots - 2, headSlots + pageSlots - 1, headSlots + pageSlots, headSlots + pageSlots + 1,
        headSlots + (3 * pageSlots) - 3, headSlots + (3 * pageSlots)
      };
      for (size_t n : counts) {
        if (n == 0) { continue; }
        EXPECT_EQ(newTOCPageCount(&f, n), tocPagesByWritingEntries(pageSize, head, n));
      }

      EXPECT_EQ(newTOCPageCount(&f, headSlots - 1), size_t(0));
      EXPECT_EQ(newTOCPageCount(&f, headSlots), size_t(1));
      EXPECT_EQ(newTOCPageCount(&f, headSlots + pageSlots - 1), size_t(2));
    }
  }
}

TEST(Storage, FRegionGrowsWithItsPageTableOrNotAtAll) {
  // an allocation that fills the last page of a file's page table needs one
  // more page than its data, for the page table to carry on in. When the file
  // could grow by the data but not by that page, the data pages used to be
  // left recorded in memory with no entries in the file, behind a page table
  // page that linked nowhere: the writer then failed or wrote in the wrong
  // place, and readers refused the file. The allocation has to fail as a
  // whole and leave the file as it was.
  using namespace hobbes::fregion;

  std::string fname = mkFName();
  try {
    imagefile* f = openFile(fname, false);

    const size_t psize     = f->page_size;
    const size_t headSlots = (restInPage(f, f->head_toc_pos) - sizeof(file_pageindex_t)) / sizeof(pagedata);
    EXPECT_TRUE(headSlots > 2);

    // leave two entries in the first page of the page table
    // (nothing is written to these pages)
    findSpace(f, pagetype::data, (headSlots - 2) * psize, 1);
    EXPECT_EQ(f->tocpages.size(), size_t(1));
    EXPECT_EQ(newTOCPageCount(f, 1), size_t(0));
    EXPECT_EQ(newTOCPageCount(f, 2), size_t(1));

    const size_t fileSize   = f->file_size;
    const size_t headTOCPos = f->head_toc_pos;
    const size_t pageCount  = f->pages.size();
    const size_t datalen    = (2 * psize) - 64;
    EXPECT_EQ(sizeOnDisk(fname), fileSize);

    // there's room for the two pages of this allocation, but not for the page that the page table needs with them
    bool failed = false;
    {
      NoFileGrowth full(fname, 2 * psize);
      try {
        findSpace(f, pagetype::data, datalen, 1);
      } catch (std::exception&) {
        failed = true;
      }
    }
    EXPECT_TRUE(failed);

    // nothing has changed, in the writer or in the file
    EXPECT_EQ(f->file_size, fileSize);
    EXPECT_EQ(f->head_toc_pos, headTOCPos);
    EXPECT_EQ(f->pages.size(), pageCount);
    EXPECT_EQ(f->tocpages.size(), size_t(1));
    EXPECT_EQ(sizeOnDisk(fname), fileSize);

    // so a reader can still open it
    {
      imagefile* rf = openFile(fname, true);
      EXPECT_EQ(rf->pages.size(), pageCount);
      EXPECT_EQ(rf->tocpages.size(), size_t(1));
      closeFile(rf);
    }

    // and the writer can carry on: in pages that it has already,
    size_t sloc = findSpace(f, pagetype::data, sizeof(size_t), sizeof(size_t));
    EXPECT_TRUE(sloc + sizeof(size_t) <= fileSize);

    // and, when there's space again, with the allocation that failed
    // (its data goes to the end of the file and the page table's new page follows it)
    size_t dloc = findSpace(f, pagetype::data, datalen, 1);
    EXPECT_EQ(dloc, fileSize);
    EXPECT_EQ(f->pages.size(), pageCount + 3);
    EXPECT_EQ(f->file_size, f->pages.size() * psize);
    EXPECT_EQ(sizeOnDisk(fname), f->file_size);
    EXPECT_EQ(f->tocpages.size(), size_t(2));
    EXPECT_EQ(f->tocpages[1], pageCount + 2);
    EXPECT_EQ(f->head_toc_pos, ((pageCount + 2) * psize) + sizeof(pagedata));

    const uint64_t mark = 0x0123456789abcdefULL;
    seekAbs(f, dloc);
    write(f, mark);

    // entries can be added to the second page of the page table, and updated there
    size_t eloc = findSpace(f, pagetype::data, psize - 100, 1);
    EXPECT_EQ(eloc, (pageCount + 3) * psize);
    updateTOCData(f, pageIndex(f, eloc), pagedata(pagetype::data, 0));

    // a new reader finds the same page table, and what was stored
    {
      imagefile* rf = openFile(fname, true);
      EXPECT_EQ(rf->pages.size(), f->pages.size());
      for (size_t p = 0; p < f->pages.size() && p < rf->pages.size(); ++p) {
        EXPECT_EQ(rf->pages[p].ptfd, f->pages[p].ptfd);
      }
      EXPECT_TRUE(rf->tocpages == f->tocpages);
      EXPECT_EQ(rf->head_toc_pos, f->head_toc_pos);

      uint64_t stored = 0;
      seekAbs(rf, dloc);
      read(rf, &stored);
      EXPECT_EQ(stored, mark);
      closeFile(rf);
    }

    closeFile(f);

    // and so does a new writer
    {
      imagefile* wf = openFile(fname, false);
      EXPECT_EQ(wf->pages.size(), pageCount + 4);
      EXPECT_EQ(wf->tocpages.size(), size_t(2));
      size_t nloc = findSpace(wf, pagetype::data, psize, 1);
      EXPECT_EQ(nloc, (pageCount + 4) * psize);
      closeFile(wf);
    }

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, FRegionReportsPageTablePageItLacks) {
  // an entry in a page of the page table that the file doesn't have is an error to report, not an index to use
  using namespace hobbes::fregion;

  std::string fname = mkFName();
  try {
    imagefile* f = openFile(fname, false);
    try {
      EXPECT_EQ(f->tocpages.size(), size_t(1));
      EXPECT_EQ(tocPageToFilePage(f, 0), file_pageindex_t(0));
      EXPECT_EXCEPTION(tocPageToFilePage(f, 1));

      const size_t firstSlots = (f->page_size - sizeof(filehead) - sizeof(file_pageindex_t)) / sizeof(pagedata);
      EXPECT_EXCEPTION(pageTOCPosition(f, firstSlots));
    } catch (...) {
      closeFile(f);
      throw;
    }
    closeFile(f);
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, FileWatchEventsAreCheckedBeforeUse) {
  // an event read from the system's queue of file changes names a watch, and
  // the watched files are found by that name -- but the system also reports
  // events that name no watch (inotify: -1, when its queue overflowed and it
  // dropped events), and those must not be looked up
  using Range = std::pair<size_t, size_t>;

  // an ordinary event: just the file that it names
  EXPECT_TRUE(fileWatchesToSweep(0, false, false, 3) == Range(0, 1));
  EXPECT_TRUE(fileWatchesToSweep(2, false, false, 3) == Range(2, 3));

  // events were dropped, so any file may have changed: all of them, whatever watch is named
  EXPECT_TRUE(fileWatchesToSweep(-1, true, false, 3) == Range(0, 3));
  EXPECT_TRUE(fileWatchesToSweep(1,  true, false, 3) == Range(0, 3));
  EXPECT_TRUE(fileWatchesToSweep(-1, true, false, 0) == Range(0, 0));

  // no watch is named, or one that isn't ours: none
  for (long wd : {-1L, 3L, 4L, static_cast<long>(std::numeric_limits<int>::max()), static_cast<long>(std::numeric_limits<int>::min())}) {
    Range r = fileWatchesToSweep(wd, false, false, 3);
    EXPECT_EQ(r.first, r.second);
  }
  Range none = fileWatchesToSweep(0, false, false, 0);
  EXPECT_EQ(none.first, none.second);

  // the watch has been removed: none
  Range gone = fileWatchesToSweep(1, false, true, 3);
  EXPECT_EQ(gone.first, gone.second);
}

DEFINE_STRUCT(BatchStepTest,
  (int, x)
);

// does the series 's' of the file hold just the values [from..to], in the order they were written?
static bool rawSeriesHolds(const std::string& fname, int from, int to) {
  cc rc;
  rc.define("f", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
  return rc.compileFn<bool()>("[x|{x=x}<-f.s][:0] == [" + str::from(from) + ".." + str::from(to) + "]")();
}

TEST(Storage, RawSeriesFailedBatchStep) {
  // the value that fills a batch makes the series allocate the next batch,
  // and that can fail. The series has to be left with room for the next
  // value when it does: it was left at the end of the full batch, and every
  // later value was stored past it
  std::string fname = mkFName();
  try {
    const int bsize = 12345;
    {
      writer f(fname);
      series<BatchStepTest> ss(&c(), &f, "s", bsize);

      BatchStepTest v;
      for (v.x = 0; v.x < bsize - 1; ++v.x) { ss(v); }
      {
        NoFileGrowth full(fname);
        EXPECT_EXCEPTION(ss(v));
        EXPECT_EXCEPTION(ss(v));
      }
      for (; v.x < 3*bsize; ++v.x) { ss(v); }
    }
    EXPECT_TRUE(rawSeriesHolds(fname, 0, 3*bsize - 1));

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

DEFINE_STRUCT(NestedArrayTest,
  (int,                                             x),
  (const hobbes::array<hobbes::array<long>*>*,      xss)
);

TEST(Storage, SeriesErrorsInCompiledCodeAreThrownWhenItReturns) {
  // Compiled code stores a value, and calls back to allocate room for its
  // arrays. What those calls threw had to get out through the compiled code,
  // which ended the process on macOS.
  for (const auto sm : {StoredSeries::Raw, StoredSeries::Compressed}) {
    std::string fname = mkFName();
    try {
      {
        writer f(fname);
        series<NestedArrayTest> ss(&c(), &f, "s", 10000, sm);

        auto nested = [](int x, size_t n) {
          auto* xss = makeArray<hobbes::array<long>*>(3);
          for (size_t i = 0; i < xss->size; ++i) {
            xss->data[i] = makeArray<long>(n);
            for (size_t j = 0; j < n; ++j) { xss->data[i]->data[j] = static_cast<long>((j + 1) * 0x9E3779B97F4A7C15UL); }
          }
          NestedArrayTest v;
          v.x   = x;
          v.xss = xss;
          return v;
        };

        ss(nested(0, 2));
        {
          NoFileGrowth full(fname);
          EXPECT_EXCEPTION(ss(nested(1, 1024 * 1024)));
        }
        if (sm == StoredSeries::Raw) {
          // (a compressed series can't go on after part of a value)
          ss(nested(2, 2));
        }
      }
      cc rc;
      rc.define("f", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
      EXPECT_TRUE(rc.compileFn<bool()>(sm == StoredSeries::Raw ? "[v.x|v<-f.s][:0] == [0, 2]" : "[v.x|v<-f.s][:0] == [0]")());
      unlink(fname.c_str());
    } catch (...) {
      unlink(fname.c_str());
      throw;
    }
  }
}

TEST(Storage, RawSeriesResumesFromItsStoredCount) {
  // a writer that resumes a series takes its place in the head batch from the
  // count stored there, so that count can't be taken as it comes
  //
  // a writer that stops between filling a batch and starting the next one
  // leaves a full batch at the head of the series, and the writer that
  // resumes the series has to start the next batch before it stores anything
  //
  // more values than a batch holds would put the next one outside of the batch
  // (or anywhere else, with a large enough count), so the resuming writer
  // leaves that batch alone as well and continues in a new one
  // (a writer that ran out of space used to leave such a count behind, and
  //  the series has to stay writable after it)
  const int bsize = 12345;
  for (uint64_t n : { uint64_t(bsize), uint64_t(bsize) + 1, uint64_t(1) << 31, uint64_t(1) << 62 }) {
    std::string fname = mkFName();
    try {
      {
        writer f(fname);
        series<BatchStepTest> ss(&c(), &f, "s", bsize);

        BatchStepTest v;
        for (v.x = 1; v.x < bsize; ++v.x) { ss(v); }
      }
      size_t count = findWord(fname, bsize - 1);

      pokeWord(fname, count, n);
      {
        writer f(fname);
        series<BatchStepTest> ss(&c(), &f, "s", bsize);

        BatchStepTest v;
        for (v.x = bsize; v.x < 3*bsize; ++v.x) { ss(v); }
      }

      // the first batch is left as the full batch that it is, with nothing more stored in it
      // (its last value was never written, so it reads as 0)
      EXPECT_EQ(readWord(fname, count), uint64_t(bsize));

      cc rc;
      rc.define("f", "inputFile :: (LoadFile \"" + fname + "\" w) => w");
      EXPECT_TRUE(rc.compileFn<bool()>("[x|{x=x}<-f.s][:0] == [1.." + str::from(bsize - 1) + "] ++ [0] ++ [" + str::from(bsize) + ".." + str::from(3*bsize - 1) + "]")());

      unlink(fname.c_str());
    } catch (...) {
      unlink(fname.c_str());
      throw;
    }
  }
}

TEST(Storage, FRegionSeriesFailedBatchStep) {
  // as RawSeriesFailedBatchStep, for the series writer in fregion.H
  std::string fname = mkFName();
  try {
    const int bsize = 12345;
    {
      fregion::writer w(fname);
      auto& s = w.series<int>("s", bsize);

      int i = 0;
      for (; i < bsize - 1; ++i) { s(i); }
      {
        NoFileGrowth full(fname);
        EXPECT_EXCEPTION(s(i));
        EXPECT_EXCEPTION(s(i));
      }
      for (; i < 3*bsize; ++i) { s(i); }
    }

    fregion::reader r(fname);
    auto& s = r.series<int>("s");
    int x = 0;
    int n = 0;
    while (s.next(&x)) {
      EXPECT_EQ(x, n);
      ++n;
    }
    EXPECT_EQ(n, 3*bsize);

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, SeriesWritersKeepTheirOwnCount) {
  // the count of values in a batch is stored in the file for readers, where
  // anything else that has the file open can change it. A writer that went by
  // it to decide when its batch was full could be made to store past the batch
  // by setting it back, so a writer counts for itself
  const int bsize = 100;
  const int part  = 77;

  std::string fname = mkFName();
  try {
    {
      writer f(fname);
      series<BatchStepTest> ss(&c(), &f, "s", bsize);

      BatchStepTest v;
      for (v.x = 1000; v.x < 1000 + part; ++v.x) { ss(v); }
      pokeWord(fname, findWord(fname, part), 0);
      for (; v.x < 1000 + 3*bsize; ++v.x) { ss(v); }
    }
    EXPECT_TRUE(rawSeriesHolds(fname, 1000, 1000 + 3*bsize - 1));

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }

  fname = mkFName();
  try {
    {
      fregion::writer w(fname);
      auto& s = w.series<int>("s", bsize);

      int i = 1000;
      for (; i < 1000 + part; ++i) { s(i); }
      pokeWord(fname, findWord(fname, part), 0);
      for (; i < 1000 + 3*bsize; ++i) { s(i); }
    }

    fregion::reader r(fname);
    auto& s = r.series<int>("s");
    int x = 0;
    int n = 0;
    while (s.next(&x)) {
      EXPECT_EQ(x, 1000 + n);
      ++n;
    }
    EXPECT_EQ(n, 3*bsize);

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, UnloadReleasesNoMoreThanWasMapped) {
  // all empty arrays in a file share one, found through the '.za' binding. It
  // is mapped as just its length word, but was released as however many
  // elements that word claimed -- and with them the mapping of the whole file,
  // under every other value loaded from it
  std::string fname = mkFName();
  try {
    uint64_t za = 0;
    {
      writer w(fname);
      *w.define<long>("x") = 42;
      za = w.fileData()->empty_array;
    }

    // a writer does not take a file whose empty array is not empty ...
    pokeWord(fname, za, uint64_t(1) << 40);
    EXPECT_EXCEPTION(writer(fname).fileData());
    pokeWord(fname, za, 0);

    // ... and does not go by its length if that changes later
    {
      writer w(fname);
      long* x = w.lookup<long>("x");
      pokeWord(fname, za, uint64_t(1) << 40);
      w.unsafeStoreArrayToOffset(1, 0);
      EXPECT_EQ(w.fileData()->mappings.size(), size_t(1));
      EXPECT_EQ(*x, 42L);
    }
    pokeWord(fname, za, 0);

    // the same for an array whose length changes while it is mapped
    {
      writer w(fname);
      long* x = w.lookup<long>("x");
      array<int>* xs = w.store<int>(10);
      xs->size = size_t(1) << 40;
      w.unmap(xs);
      EXPECT_EQ(w.fileData()->mappings.size(), size_t(1));
      EXPECT_EQ(*x, 42L);
    }
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

DEFINE_STRUCT(
  CFModelTest,
  (uint8_t, sensor),
  (uint8_t, level)
);

// change the stored state that the first batch of a compressed series is
// decoded from (and appended to): its encoder state, its models and the
// first segment of its bits
template <typename T, typename F>
  static void pokeFirstCBatch(const std::string& fname, const std::string& sname, const F& poke) {
    using namespace hobbes::fregion;
    using PModel = typename compress<T>::PModel;

    imagefile* f = openFile(fname, false);

    // the binding holds the head node, and a node is {1, batch, next}
    auto* head    = reinterpret_cast<uint64_t*>(mapFileData(f, f->bindings.at(sname).offset, sizeof(uint64_t)));
    auto* node    = reinterpret_cast<uint64_t*>(mapFileData(f, *head, 3*sizeof(uint64_t)));
    auto* batch   = reinterpret_cast<cbatch*>(mapFileData(f, node[1], sizeof(cbatch)));
    auto* model   = reinterpret_cast<PModel*>(mapFileData(f, batch->initModel, sizeof(PModel)));
    auto* scratch = reinterpret_cast<PModel*>(mapFileData(f, batch->scratchModel, sizeof(PModel)));
    auto* seg     = reinterpret_cast<cbatchseg*>(mapFileData(f, batch->headBitBuffer, sizeof(cbatchseg)));

    poke(batch, model, scratch, seg);

    unmapFileData(f, seg, sizeof(cbatchseg));
    unmapFileData(f, scratch, sizeof(PModel));
    unmapFileData(f, model, sizeof(PModel));
    unmapFileData(f, batch, sizeof(cbatch));
    unmapFileData(f, node, 3*sizeof(uint64_t));
    unmapFileData(f, head, sizeof(uint64_t));
    closeFile(f);
  }

// does a script's read of the series in the file at 'path' end in the error
// for a corrupt model?
//
// The read is made in a child process, because the error can't always be
// delivered: libgcc 13.1-13.3 and 14.1-14.2 can lose track of unwind info that
// is registered at run time, as it is for compiled code (GCC PR119151, fixed
// in 13.4, 14.3 and 15.1).  Once an earlier registration has been removed, a
// later one whose code spans the address the earlier one started at is found
// only for addresses below it.  An exception that meets a frame above that
// address finds no way past it and std::terminate is called instead.  Ubuntu
// 24.04 ships libgcc 14.2, and there this read is lost in about one run in
// ten on some machines.  (On macOS with some LLVM versions no exception gets
// through compiled code.)
//
// So the child also accepts the error in its terminate handler, but only if
// the unwinder can't walk from there to the frame that made the read.  If it
// can, then something other than lost unwind info stopped the error (it left
// a noexcept function, say) and that is a failure.  (Not on macOS, where a
// backtrace gets past compiled code that an exception does not.)
//
// What this gives up: a run where the error is refused but can't be delivered
// passes, with only a line of output to show for it.  Whether an error gets
// through compiled code at all is checked in process elsewhere (as in Arrays,
// except on macOS); here the question is whether the read is refused.
//
// The child is a fork of this process rather than a new program, so it could
// hang on a lock that a thread of an earlier test group held at the fork.
// Those threads sit idle in accept/read; a hang is reported as a failure.
// The child leaves by _exit, so a coverage build doesn't count what it ran.
struct ScriptReadChild {
  enum { Refused = 40, NotRefused, OtherError, RefusedButNotDelivered, StoppedShortOfCaller };
  static constexpr const char* expect = "Corrupt compressed series model";

  // an address in the frame that makes the read: its frame address, which the
  // frames beneath it lie at or below and which its own CFA (its caller's stack
  // pointer at the call) lies above, whichever function 'run' is compiled into.
  // (Not the address of a local: under AddressSanitizer a local whose address
  // is kept can be moved off the stack, and then says nothing about frames.)
  static inline const char* callerMark = nullptr;

#if !defined(__APPLE__)
  static _Unwind_Reason_Code reachesCaller(struct _Unwind_Context* ctx, void* reached) {
    // (strictly above: a frame called from the marked one may start right at it)
    if (reinterpret_cast<const char*>(_Unwind_GetCFA(ctx)) > callerMark) {
      *static_cast<bool*>(reached) = true;
      return _URC_NORMAL_STOP;
    }
    return _URC_NO_REASON;
  }
#endif

  [[noreturn]] static void terminated() {
    int r = OtherError;
    try {
      if (auto e = std::current_exception()) std::rethrow_exception(e);
    } catch (std::exception& ex) {
      if (strstr(ex.what(), expect) != nullptr) {
        bool reached = false;
#if !defined(__APPLE__)
        _Unwind_Backtrace(&reachesCaller, &reached);
#endif
        r = reached ? StoppedShortOfCaller : RefusedButNotDelivered;
      }
    } catch (...) {
    }
    _exit(r);
  }

  [[noreturn]] static void run(const std::string& path) {
    callerMark = static_cast<const char*>(__builtin_frame_address(0));
    std::set_terminate(&terminated);

    int r = OtherError;
    try {
      // (a compiler per file, since each of these files has the same type)
      hobbes::cc c;
      c.define("cdb", "inputFile::(LoadFile \"" + path + "\" w)=>w");
      c.compileFn<long()>("size(cdb.xs[0:])")();
      r = NotRefused;
    } catch (std::exception& ex) {
      if (strstr(ex.what(), expect) != nullptr) r = Refused;
    } catch (...) {
    }
    _exit(r);
  }
};

static bool scriptReadIsRefused(const std::string& path) {
  std::cout.flush();
  std::cerr.flush();
  pid_t pid = fork();
  if (pid == -1) {
    std::cout << "      (failed to fork: " << strerror(errno) << ")" << std::endl;
    return false;
  }
  if (pid == 0) {
    ScriptReadChild::run(path);
  }

  // (a child that hangs is a failure rather than a hung test run)
  int ws = 0;
  const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(120);
  for (;;) {
    pid_t w = waitpid(pid, &ws, WNOHANG);
    if (w == pid) break;
    if (w == -1 && errno != EINTR) {
      const int err = errno;
      // (it can't be waited for, so stop it and reap it as far as that can be
      // done; unless there is no such child, when the pid may be another's)
      if (err != ECHILD) {
        kill(pid, SIGKILL);
        while (waitpid(pid, &ws, 0) == -1 && errno == EINTR) { }
      }
      std::cout << "      (failed to wait for the script read: " << strerror(err) << ")" << std::endl;
      return false;
    }
    if (std::chrono::steady_clock::now() >= deadline) {
      kill(pid, SIGKILL);
      while (waitpid(pid, &ws, 0) == -1 && errno == EINTR) { }
      std::cout << "      (the script read did not finish)" << std::endl;
      return false;
    }
    std::this_thread::sleep_for(std::chrono::milliseconds(10));
  }

  const int r = WIFEXITED(ws) ? WEXITSTATUS(ws) : -1;
  if (r == ScriptReadChild::Refused) return true;
  if (r == ScriptReadChild::RefusedButNotDelivered) {
    std::cout << "      (script read refused, but the error could not be thrown through compiled code)" << std::endl;
    return true;
  }
  std::cout << "      (script read of a corrupt model: "
            << (r == ScriptReadChild::NotRefused ? std::string("no error")
                : r == ScriptReadChild::OtherError ? std::string("an unexpected error")
                : r == ScriptReadChild::StoppedShortOfCaller ? std::string("the error was thrown but stopped short of the caller")
                : WIFSIGNALED(ws) ? "the reader was killed by signal " + std::to_string(WTERMSIG(ws))
                : WIFEXITED(ws) ? "the reader exited with unexpected status " + std::to_string(WEXITSTATUS(ws))
                : "the reader ended with unexpected wait status " + std::to_string(ws))
            << ")" << std::endl;
  return false;
}

static size_t readCFModelTests(const std::string& fname) {
  hobbes::fregion::creader r(fname);
  auto& xs = r.series<CFModelTest>("xs");
  CFModelTest x;
  size_t n = 0;
  while (xs.next(&x)) { ++n; }
  return n;
}

static void appendCFModelTest(const std::string& fname) {
  hobbes::fregion::cwriter w(fname);
  CFModelTest x;
  x.sensor = 3;
  x.level  = 4;
  w.series<CFModelTest>("xs")(x);
}

TEST(Storage, CFRegionRejectsCorruptModelFrequencies) {
  // a batch of a compressed series is decoded from symbol frequencies stored
  // in the file, and the decoder's range arithmetic only holds while each
  // table of them sums to at most arithn::fmax (a writer stores nothing
  // else). Both readers used to build their tables from whatever was stored:
  // the decoder's range then left its 16 bits, an escaped symbol was read
  // from far outside of the symbol set, and counting it was a write past the
  // end of the frequency table (or the range was empty, and divided by).
  using PModel = hobbes::fregion::compress<CFModelTest>::PModel;
  using hobbes::fregion::arithn;
  using hobbes::fregion::cbatch;
  using hobbes::fregion::cbatchseg;

  std::string fname = mkFName();
  std::string wide  = mkFName();
  std::string empty = mkFName();
  std::string late  = mkFName();
  std::string state = mkFName();
  auto cleanup = [&]() {
    unlink(fname.c_str());
    unlink(wide.c_str());
    unlink(empty.c_str());
    unlink(late.c_str());
    unlink(state.c_str());
  };
  try {
    {
      hobbes::fregion::cwriter w(fname);
      CFModelTest x;
      x.sensor = 1;
      x.level  = 2;
      w.series<CFModelTest>("xs")(x);
    }
    EXPECT_EQ(readCFModelTests(fname), size_t(1));

    // frequencies whose sum wraps around: the first byte widens the decoder's
    // range past 16 bits, and the second byte's escaped symbol is 1575 of 256
    copyFile(fname, wide);
    pokeFirstCBatch<CFModelTest>(wide, "xs", [](cbatch*, PModel* m, PModel*, cbatchseg* s) {
      memset(reinterpret_cast<void*>(m), 0, sizeof(PModel));
      memset(s->bits, 0, sizeof(s->bits));
      m->at<0>().activeFreqs[0] = 0xFFFFFFFF;
      m->at<0>().activeFreqs[1] = 58336;
      m->at<1>().activeFreqs[6] = 1;
      s->bits[0] = 0x95;
    });
    EXPECT_EXCEPTION_MSG(readCFModelTests(wide), std::exception, "Corrupt compressed series model");

    // one frequency as large as the decoder's whole range, which leaves it
    // an empty range to divide by
    copyFile(fname, empty);
    pokeFirstCBatch<CFModelTest>(empty, "xs", [](cbatch*, PModel* m, PModel*, cbatchseg* s) {
      memset(reinterpret_cast<void*>(m), 0, sizeof(PModel));
      memset(s->bits, 0, sizeof(s->bits));
      m->at<0>().activeFreqs[0] = 65536;
    });
    EXPECT_EXCEPTION_MSG(readCFModelTests(empty), std::exception, "Corrupt compressed series model");

    // wrapping frequencies held back as the pending counts, which replace
    // the active ones as soon as the first symbol is read
    copyFile(fname, late);
    pokeFirstCBatch<CFModelTest>(late, "xs", [](cbatch*, PModel* m, PModel* sm, cbatchseg* s) {
      memset(reinterpret_cast<void*>(m), 0, sizeof(PModel));
      memset(s->bits, 0, sizeof(s->bits));
      m->at<0>().freqs[0] = 0xFFFFFFFF;
      m->at<0>().freqs[1] = 58336;
      m->at<0>().c        = arithn::fmax;

      // and the same in the model that a writer resumes from
      sm->at<1>().activeFreqs[0] = 0xFFFFFFFF;
      sm->at<1>().activeFreqs[1] = 58336;
    });
    EXPECT_EXCEPTION_MSG(readCFModelTests(late), std::exception, "Corrupt compressed series model");
    EXPECT_EXCEPTION_MSG(appendCFModelTest(late), std::exception, "Corrupt compressed series model");

    // a writer also resumes from a stored encoder range, which has to be one
    // that the encoder could have left there
    copyFile(fname, state);
    pokeFirstCBatch<CFModelTest>(state, "xs", [](cbatch* b, PModel*, PModel*, cbatchseg*) {
      b->low  = arithn::chalf;
      b->high = arithn::cmax;
    });
    EXPECT_EXCEPTION_MSG(appendCFModelTest(state), std::exception, "invalid encoder state");

    // (the untouched file can still be appended to and read)
    appendCFModelTest(fname);
    EXPECT_EQ(readCFModelTests(fname), size_t(2));

    // and the reader for scripts refuses them as well
    EXPECT_TRUE(scriptReadIsRefused(wide));
    EXPECT_TRUE(scriptReadIsRefused(late));

    cleanup();
  } catch (...) {
    cleanup();
    throw;
  }
}

DEFINE_STRUCT(
  CFColorTest,
  (MyColor, color)
);

TEST(Storage, CFRegionRefusesSymbolsOutsideOfTheModel) {
  // an enumeration is compressed with a model of just its own constructors,
  // so a value that is none of them can't be looked up in that model
  std::string fname = mkFName();
  try {
    {
      hobbes::fregion::cwriter w(fname);
      auto& xs = w.series<CFColorTest>("xs");

      CFColorTest x;
      x.color = MyColor::Blue();
      xs(x);

      x.color.value = static_cast<MyColor::Enum>(200);
      EXPECT_EXCEPTION_MSG(xs(x), std::exception, "outside of its model's symbol set");
    }
    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// lay out a shared memory segment the way a queue writer would, so that a
// single field can be corrupted in it the way a buggy or hostile producer
// sharing the segment could
struct TestQueueSegment {
  std::string name;
  int         fd;
  uint8_t*    mem;
  size_t      total;
  size_t      metaLen;

  TestQueueSegment(size_t valsz, size_t count, size_t metasz) {
    long pg = sysconf(_SC_PAGESIZE);
    this->name  = "/hobbes-unittest-q." + str::from(getpid());
    this->total = 4 * static_cast<size_t>(pg);

    shm_unlink(this->name.c_str());
    this->fd = shm_open(this->name.c_str(), O_RDWR | O_CREAT, 0600);
    if (this->fd < 0 || ftruncate(this->fd, this->total) != 0) {
      throw std::runtime_error("cannot make a test queue segment");
    }
    this->mem = reinterpret_cast<uint8_t*>(mmap(nullptr, this->total, PROT_READ|PROT_WRITE, MAP_SHARED, this->fd, 0));

    auto* h = reinterpret_cast<storage::ShQueueHeader*>(this->mem);
    h->ready  = 1;
    h->valsz  = valsz;
    h->count  = count;
    h->metasz = metasz;

    this->metaLen = align<size_t>(sizeof(storage::ShQueueHeader) + metasz, static_cast<size_t>(pg));
    auto* q = reinterpret_cast<storage::ShQueueData*>(this->mem + this->metaLen);
    q->wstate = 0;
    q->ri     = 0;
    q->wi     = 1;
  }

  ~TestQueueSegment() {
    munmap(this->mem, this->total);
    close(this->fd);
    shm_unlink(this->name.c_str());
  }

  storage::ShQueueHeader* header() { return reinterpret_cast<storage::ShQueueHeader*>(this->mem); }
  storage::ShQueueData*   control() { return reinterpret_cast<storage::ShQueueData*>(this->mem + this->metaLen); }
  uint8_t*                data() { return this->mem + this->metaLen + sizeof(storage::ShQueueData); }

  void readOneValue() {
    storage::QueueConnection qc = storage::consumeQueue(this->name);
    storage::reader rd(qc, storage::WaitPolicy::Spin);
    volatile uint8_t v = 0;
    if (uint8_t* p = rd.pollNext()) { v = *p; }
    (void)v;
  }
};

TEST(Storage, CorruptQueueSegmentsAreRejected) {
  // a producer shares this segment with the reader and fills in the header,
  // the read/write indexes and each page's byte count. hog's group socket
  // lets any process that can reach it hand over a segment, so one producer
  // must not be able to take a collector down for every other group.

  // as laid out by a writer, a value reads back
  { TestQueueSegment s(64, 4, 16); s.readOneValue(); }

  // a meta-data section that does not fit in the segment puts the control
  // block and the data outside the mapping
  {
    TestQueueSegment s(64, 4, 16);
    s.header()->metasz = size_t(1) << 40;
    EXPECT_EXCEPTION(s.readOneValue());
  }

  // metadata size arithmetic must not wrap before the control block is checked
  {
    TestQueueSegment s(64, 4, 16);
    s.header()->metasz = std::numeric_limits<size_t>::max();
    EXPECT_EXCEPTION(s.readOneValue());
  }

  // the shared indexes cannot represent a queue with more than 32-bit slots
  {
    TestQueueSegment s(1, size_t(std::numeric_limits<uint32_t>::max()) + 1, 16);
    EXPECT_EXCEPTION(s.readOneValue());
  }

  // a queue of no values divides by zero when the read index advances
  {
    TestQueueSegment s(64, 0, 16);
    EXPECT_EXCEPTION(s.readOneValue());
  }

  // values that do not fit in what is left of the segment
  {
    TestQueueSegment s(size_t(1) << 40, 4, 16);
    EXPECT_EXCEPTION(s.readOneValue());
  }

  // a read index past the end of the queue addresses memory outside it
  {
    TestQueueSegment s(64, 4, 16);
    s.control()->ri = 0x10000000;
    s.control()->wi = 0;
    EXPECT_EXCEPTION(s.readOneValue());
  }

  // a write index past the end of the queue never equals the read index, which
  // stays inside it: the queue was never empty, and the reader went around the
  // same values for good. The last position in the queue is still a good one.
  {
    TestQueueSegment seg(64, 4, 16);
    seg.control()->wi = 3;
    seg.readOneValue();

    seg.control()->wi = 4;
    EXPECT_EXCEPTION_MSG(seg.readOneValue(), std::exception, "write index 4 out of range");

    storage::QueueConnection qc = storage::consumeQueue(seg.name);
    storage::reader rd(qc, storage::WaitPolicy::Spin);
    EXPECT_EXCEPTION_MSG(rd.next(0, []{}), std::exception, "write index 4 out of range");

    // (and where the read index is the same number, which made the queue look empty)
    seg.control()->ri = 0xFFFFFFFF;
    seg.control()->wi = 0xFFFFFFFF;
    EXPECT_EXCEPTION_MSG(rd.next(0, []{}), std::exception, "out of range");
  }

  // a page whose end word claims more bytes than the page holds: the count
  // sized a memcpy straight out of the mapping
  {
    TestQueueSegment s(64, 4, 16);
    *reinterpret_cast<uint32_t*>(s.data() + 64 - sizeof(uint32_t)) = (2u << 24) | 0xFFFFFF;

    storage::QueueConnection qc = storage::consumeQueue(s.name);
    storage::reader rd(qc, storage::WaitPolicy::Spin);
    storage::rpipe p(&rd);
    std::vector<uint8_t> buf(1024);
    uint8_t st = 0;
    EXPECT_EXCEPTION(p.read(buf.data(), buf.size(), &st, 0, []{}));
  }
}

TEST(Storage, UndecidedQueuePageDoesNotHoldTheReader) {
  // An unreliable writer publishes a page as tentative and says how it ends a
  // few instructions later. The state is the writer's to set, and a reader
  // used to spin on a page that was never given one with no way to be
  // stopped: the timeout function of the read was not called from that wait.
  struct Stop { };
  const size_t valsz = 64;

  TestQueueSegment s(valsz, 4, 16);
  auto* pend = reinterpret_cast<uint32_t*>(s.data() + valsz - sizeof(uint32_t));
  *pend = (static_cast<uint32_t>(PRIV_HSTORE_PAGE_STATE_TENTATIVE) << 24) | 8;

  storage::QueueConnection qc = storage::consumeQueue(s.name);
  storage::reader rd(qc, storage::WaitPolicy::Spin);
  EXPECT_TRUE(!rd.pageUndecided());

  // reading a transaction
  {
    storage::rpipe p(&rd);
    uint8_t buf[8];
    uint8_t st = 0xFF;
    size_t  timeouts = 0;
    bool    undecided = false;
    bool    stopped = false;
    try {
      p.read(buf, sizeof(buf), &st, 1000000, [&]() {
        undecided = rd.pageUndecided();
        if (++timeouts == 3) { throw Stop(); }
      });
    } catch (Stop&) {
      stopped = true;
    }
    EXPECT_TRUE(stopped);
    EXPECT_TRUE(undecided);
    EXPECT_EQ(timeouts, size_t(3));
    EXPECT_TRUE(!rd.pageUndecided());

    // the page is still in the queue, for when its writer does decide
    EXPECT_EQ(s.control()->ri, uint32_t(0));
  }

  // discarding pages, as hog does after an error in a session
  {
    bool stopped = false;
    try {
      rd.discardPage(1000000, [&]() {
        if (rd.pageUndecided()) { throw Stop(); }
      });
    } catch (Stop&) {
      stopped = true;
    }
    EXPECT_TRUE(stopped);
    EXPECT_TRUE(!rd.pageUndecided());
    EXPECT_EQ(s.control()->ri, uint32_t(0));
  }

  // once the writer has decided, the page reads as usual
  *pend = (static_cast<uint32_t>(PRIV_HSTORE_PAGE_STATE_COMMIT) << 24) | 8;
  {
    storage::rpipe p(&rd);
    uint8_t buf[8];
    uint8_t st = 0xFF;
    bool    waited = false;
    EXPECT_EQ(p.read(buf, sizeof(buf), &st, 1000000, [&]() { waited = true; }), sizeof(buf));
    EXPECT_TRUE(!waited);
    EXPECT_EQ(st, PRIV_HSTORE_PAGE_STATE_COMMIT);
    EXPECT_EQ(s.control()->ri, uint32_t(1));
  }
}

#if defined(__linux__)
TEST(Storage, QueueReaderAllocatesNothingOfASparseSegment) {
  // The size of a segment is whatever its producer made the file, and
  // extending a file costs the producer nothing. A reader that populated its
  // mapping allocated every page the producer had not, as much as there was
  // room for in shared memory, before it had looked at the header.
  const size_t sparse = 64 * 1024 * 1024;

  TestQueueSegment s(64, 4, 16);
  EXPECT_EQ(ftruncate(s.fd, static_cast<off_t>(sparse)), 0);

  storage::QueueConnection qc = storage::consumeQueue(s.name);
  EXPECT_EQ(qc.datasz, sparse);

  storage::reader rd(qc, storage::WaitPolicy::Spin);
  EXPECT_TRUE(rd.pollNext() != nullptr);

  struct stat sb;
  EXPECT_EQ(fstat(s.fd, &sb), 0);
  EXPECT_TRUE(static_cast<size_t>(sb.st_blocks) * 512 < sparse / 2);

  munmap(qc.data, qc.datasz);
}
#endif

#if defined(__linux__) && defined(F_SETLEASE)
TEST(Storage, LeasedQueueSegmentDoesNotStallItsReader) {
  // A segment is a file that its producer owns, and the owner of a file may
  // take a lease on it. An open of a leased file waits until the holder gives
  // the lease up or the kernel takes it away (lease-break-time, 45 seconds by
  // default), and hog opens segments on the thread that serves every group.
  // So the open has to fail instead of waiting.
  const std::string name = "/hobbes-unittest-lease." + str::from(getpid());
  shm_unlink(name.c_str());

  // (a lease to write is only given on a file that nothing else has open)
  int fd = shm_open(name.c_str(), O_RDWR | O_CREAT, 0600);
  EXPECT_TRUE(fd >= 0);
  EXPECT_EQ(ftruncate(fd, 4 * sysconf(_SC_PAGESIZE)), 0);

  // (the segment is not a queue, so this fails either way: what is checked is
  // that it fails at the open, and at once)

  // the kernel asks the holder for the lease with SIGIO, and this one ignores it
  auto old = signal(SIGIO, SIG_IGN);

  // (not every filesystem gives leases: there is nothing to check where this one does not)
  const bool leased = fcntl(fd, F_SETLEASE, F_WRLCK) == 0;
  bool refused = false;
  const auto t0 = std::chrono::steady_clock::now();
  if (leased) {
    try {
      storage::consumeQueue(name);
    } catch (std::exception& ex) {
      refused = std::string(ex.what()).find("Failed to open shared memory") != std::string::npos;
    }
    fcntl(fd, F_SETLEASE, F_UNLCK);
  }
  const auto dt = std::chrono::steady_clock::now() - t0;
  signal(SIGIO, old);
  close(fd);
  shm_unlink(name.c_str());

  EXPECT_TRUE(!leased || refused);
  EXPECT_TRUE(dt < std::chrono::seconds(10));
  if (!leased) {
    std::cout << "    (no lease was given on a shared memory segment here, so nothing was checked)" << std::endl;
  }
}
#endif

TEST(Storage, QueueWriterRejectsOverflowingLayouts) {
  const std::string name = "/hobbes-unittest-overflow." + str::from(getpid());
  EXPECT_EXCEPTION(storage::writer(storage::bytes(), name, std::numeric_limits<size_t>::max(), 2, storage::WaitPolicy::Spin));
  EXPECT_EXCEPTION(storage::writer(storage::bytes(), name, 1, size_t(std::numeric_limits<uint32_t>::max()) + 1, storage::WaitPolicy::Spin));
  // (a queue of one value is always both full and empty)
  EXPECT_EXCEPTION(storage::writer(storage::bytes(), name, 64, 1, storage::WaitPolicy::Spin));
}

TEST(Storage, ReliablePipeMadeOnAFullQueueWaitsForAPage) {
  const std::string name = "/hobbes-unittest-full." + str::from(getpid());

  // a queue of two values is full with one in it
  for (bool commitFirst : {true, false}) {
    storage::writer w(storage::bytes(), name, 64, 2, storage::WaitPolicy::Spin);
    storage::reader rd(storage::consumeQueue(name), storage::WaitPolicy::Spin);
    w.next();
    w.push();
    EXPECT_TRUE(w.pollNext() == nullptr);

    // an unreliable pipe has nowhere to put a value, and drops it
    const uint32_t x = 42;
    storage::wpipe u(&w, storage::Unreliable);
    EXPECT_TRUE(!u.write(reinterpret_cast<const uint8_t*>(&x), sizeof(x)));

    // the reader makes room once the reliable pipe is waiting for it
    size_t waits = 0;
    storage::wpipe p(&w, storage::Reliable, 1000, [&]() {
      if (waits++ == 0) {
        rd.pop();
      }
    });
    EXPECT_EQ(waits, size_t(0));

    // nothing was written, so a commit publishes nothing (this wrote through a null page)
    if (commitFirst) {
      p.commit();
      EXPECT_TRUE(waits > 0);
      EXPECT_TRUE(rd.pollNext() == nullptr);
    }

    // and a value is kept until there is a page for it (this was dropped)
    EXPECT_TRUE(p.write(reinterpret_cast<const uint8_t*>(&x), sizeof(x)));
    EXPECT_TRUE(waits > 0);
    EXPECT_TRUE(rd.pollNext() == nullptr);

    // (the queue is full again when this is committed, so the pipe waits for it to be read)
    uint32_t y = 0, end = 0;
    std::thread reading([&]() {
      const uint8_t* d = rd.next(0, []() {});
      memcpy(&y, d, sizeof(y));
      memcpy(&end, d + 64 - sizeof(end), sizeof(end));
      rd.pop();
    });
    p.commit();
    reading.join();
    EXPECT_EQ(y, x);
    EXPECT_EQ(end, (static_cast<uint32_t>(PRIV_HSTORE_PAGE_STATE_COMMIT) << 24) | static_cast<uint32_t>(sizeof(x)));
  }
}

TEST(Storage, WriterRejectsOutOfRangeSharedReadIndex) {
  const std::string name = "/hobbes-unittest-bad-ri." + str::from(getpid());
  storage::writer w(storage::bytes(), name, 64, 4, storage::WaitPolicy::Spin);
  *w.config().readerIndex = 0x10000000;
  EXPECT_EXCEPTION_MSG(w.pollNext(), std::exception, "read index 268435456 out of range");
  EXPECT_EXCEPTION_MSG(w.next(), std::exception, "read index 268435456 out of range");
}

TEST(Storage, HStoreRegistrationReconnectsAfterConsumerRestart) {
  const auto access = storage::SharedMemAccess::Owner;
  const std::string group = "rc-" + str::from(getpid());
  const auto pt = storage::thisProcThread();
  const std::string shmname = storage::sharedMemName(group, pt);
  storage::writer producer(storage::bytes(), shmname, 64, 4, storage::WaitPolicy::Spin, access);
  FdCloser host(storage::makeGroupHost(group, storage::defaultStoreDir(), access));
  int producerSocket = -1;
  storage::registerSHMAlloc(&producerSocket, group.c_str(), storage::WaitPolicy::Spin, false, pt);
  auto acceptRegistration = [](int listener) {
    pollfd pfd = {listener, POLLIN, 0};
    if (poll(&pfd, 1, 5000) != 1) {
      throw std::runtime_error("timed out waiting for local test registration");
    }
    int peer = accept(listener, nullptr, nullptr);
    if (peer < 0) { throw std::runtime_error("failed to accept local test registration"); }
    if (storage::localPeerUid(peer) != geteuid()) { close(peer); throw std::runtime_error("unexpected peer UID"); }
    uint32_t version = 0;
    storage::mqread(peer, reinterpret_cast<uint8_t*>(&version), sizeof(version));
    if (version != HSTORE_VERSION) { close(peer); throw std::runtime_error("wrong hstore test version"); }
    uint8_t registration[1 + sizeof(storage::ProcThread)];
    storage::mqread(peer, registration, sizeof(registration));
    return peer;
  };
  FdCloser consumer(acceptRegistration(host.fd));
  consumer.reset();
  host.reset();

  FdCloser restartedHost(storage::makeGroupHost(group, storage::defaultStoreDir(), access));
  storage::reconnectSHM(&producerSocket, group.c_str(), storage::WaitPolicy::Spin, {pt});
  consumer.fd = acceptRegistration(restartedHost.fd);

  *producer.next() = 0x41;
  producer.push();
  storage::QueueConnection qc = storage::consumeQueue(shmname, geteuid(), access);
  uint8_t value = 0;
  {
    storage::reader reader(qc, storage::WaitPolicy::Spin);
    value = *reader.next(0, []{});
    reader.pop();
  }
  munmap(qc.data, qc.datasz);
  EXPECT_EQ(value, 0x41);

  consumer.reset();
  close(producerSocket);
  restartedHost.reset();
  unlink((storage::defaultStoreDir() + "/hobbes-" + std::to_string(geteuid()) + "/hstore." + group + ".sk").c_str());
}

TEST(Storage, HStoreQueueCanReattachAfterProducerAndConsumerRestarts) {
  const auto access = storage::SharedMemAccess::Owner;
  const std::string name = "/hobbes-unittest-rec." + str::from(getpid());
  auto consume = [&](uint8_t expected) {
    storage::QueueConnection qc = storage::consumeQueue(name, geteuid(), access);
    {
      storage::reader rd(qc, storage::WaitPolicy::Spin);
      EXPECT_EQ(*rd.next(0, []{}), expected);
      rd.pop();
    }
    munmap(qc.data, qc.datasz);
  };
  {
    storage::writer wr(storage::bytes(), name, 64, 4, storage::WaitPolicy::Spin, access);
    *wr.next() = 0x31;
    wr.push();
    consume(0x31);
    *wr.next() = 0x32;
    wr.push();
    consume(0x32);
  }
  {
    storage::writer wr(storage::bytes(), name, 64, 4, storage::WaitPolicy::Spin, access);
    *wr.next() = 0x33;
    wr.push();
    consume(0x33);
  }
}

TEST(Storage, HStoreRegistrationDeniesADifferentUid) {
  // a real peer of a different UID needs root to create; elsewhere the
  // owner-mode mqconnect test covers rejection of kernel-reported credentials
  if (geteuid() != 0) {
    return;
  }
  const auto access = storage::SharedMemAccess::Owner;
  char base[] = "/tmp/hobbes-peer-XXXXXX";
  EXPECT_TRUE(mkdtemp(base) != nullptr);
  EXPECT_EQ(chmod(base, 0755), 0);
  const std::string group = "denied-" + str::from(getpid());
  FdCloser host(storage::makeGroupHost(group, base, access));
  const std::string publicSocket = std::string(base) + "/public.sk";
  const std::string servicePath = std::string(base) + "/hobbes-0/hstore." + group + ".sk";
  // a deliberately public socket lets the different UID reach the credential check
  FdCloser pub(storage::mqlisten(publicSocket, 0666));

  pid_t child = fork();
  EXPECT_TRUE(child >= 0);
  if (child == 0) {
    if (setgid(65534) != 0 || setuid(65534) != 0) { _exit(1); }
    // the service's 0700 directory keeps another UID from its socket
    try {
      FdCloser c(storage::mqconnect(servicePath));
      _exit(2);
    } catch (const std::exception&) {
    }
    try {
      FdCloser c(storage::mqconnect(publicSocket));
    } catch (const std::exception&) {
      _exit(3);
    }
    _exit(0);
  }

  pollfd pfd = {pub.fd, POLLIN, 0};
  EXPECT_EQ(poll(&pfd, 1, 5000), 1);
  FdCloser accepted(accept(pub.fd, nullptr, nullptr));
  EXPECT_TRUE(accepted.fd >= 0);
  EXPECT_NEQ(storage::localPeerUid(accepted.fd), geteuid());
  int status = 0;
  EXPECT_EQ(waitpid(child, &status, 0), child);
  EXPECT_TRUE(WIFEXITED(status) && WEXITSTATUS(status) == 0);
  accepted.reset();
  pub.reset();
  host.reset();
  std::error_code ignored;
  std::filesystem::remove_all(base, ignored);
}

// a binding as the environment of a file has it: 'offset' is where its data
// is, and 'boffset' is where the environment keeps that offset
static fregion::binding storedBinding(const std::string& fname, const std::string& vname) {
  fregion::reader r(fname);
  return r.fileData()->bindings.at(vname);
}

using FileUse = std::function<void(const std::string&)>;

// is a copy of a file with one word of it replaced refused with an error?
// (a use that goes wrong in some other way has to say so with a logic_error)
static bool rejectsWith(const std::string& fname, size_t off, uint64_t w, const FileUse& use) {
  std::string bad = mkFName();
  copyFile(fname, bad);
  pokeWord(bad, off, w);

  bool threw = false;
  try {
    use(bad);
  } catch (std::runtime_error&) {
    threw = true;
  } catch (...) {
    unlink(bad.c_str());
    throw;
  }
  unlink(bad.c_str());
  return threw;
}

// offsets that no file here holds: the first byte past its end, one far
// beyond it, and one that wraps to a small number when a size is added to it
static std::vector<uint64_t> offsetsOutside(const std::string& fname) {
  fregion::reader r(fname);
  return { r.fileData()->file_size, uint64_t(1) << 40, ~uint64_t(7) };
}

TEST(Storage, CorruptBindingOffsetsAreRejected) {
  // the environment says where each binding's data is, and that offset is
  // followed before any of the nodes, batches and lengths checked above. It
  // comes out of the file just as they do, so one that points outside the file
  // has to be refused rather than mapped -- by a reader, and by a writer that
  // picks the file up again, which follows the same offsets to find where it
  // left off.
  std::string fname = mkFName();
  try {
    {
      fregion::writer w(fname);
      auto& s = w.series<int>("s", 4);
      auto& t = w.series<int>("t", 4);
      w.recordOrdering("log", s, t);
      for (int i = 0; i < 6; ++i) { s(100 + i); t(i); }
      *w.define<int64_t>("n") = 42;
      w.define("str", std::string("hello"));
      w.defineArray<int64_t>("a", 8)->data[0] = 7;
    }

    FileUse readSeries = [](const std::string& f) {
      if (readSeriesToEnd<int>(f, "s") != 6) { throw std::logic_error("wrong series length"); }
    };
    FileUse readOrdering = [](const std::string& f) {
      fregion::reader r(f);
      auto log = r.ordering("log");
      size_t n = 0;
      log.match<int>("s", [&n](const int&) { ++n; });
      log.match<int>("t", [&n](const int&) { ++n; });
      while (log.next()) { }
      if (n != 12) { throw std::logic_error("wrong ordering length"); }
    };
    FileUse readLong = [](const std::string& f) {
      fregion::reader r(f);
      if (*r.definition<int64_t>("n") != 42) { throw std::logic_error("wrong definition"); }
    };
    FileUse readString = [](const std::string& f) {
      fregion::reader r(f);
      std::string x;
      r.definition("str", &x);
      if (x != "hello") { throw std::logic_error("wrong definition"); }
    };
    FileUse readArray = [](const std::string& f) {
      fregion::reader r(f);
      const auto* a = r.arrayDefinition<int64_t>("a");
      if (a->size != 8 || a->data[0] != 7) { throw std::logic_error("wrong array"); }
    };
    FileUse resumeSeries = [](const std::string& f) { fregion::writer w(f); w.series<int>("s", 4)(106); };
    FileUse resumeLong   = [](const std::string& f) { fregion::writer w(f); *w.define<int64_t>("n") = 43; };
    FileUse resumeString = [](const std::string& f) { fregion::writer w(f); w.define("str", std::string("world")); };
    FileUse resumeArray  = [](const std::string& f) {
      fregion::writer w(f);
      auto* a = w.defineArray<int64_t>("a", 8);
      if (a->size != 8 || a->data[0] != 7) { throw std::logic_error("wrong array"); }
      a->data[0] = 8;
    };

    // every use of a binding starts from the offset that the environment has for it
    const std::vector<std::pair<std::string, FileUse>> uses = {
      { "s", readSeries }, { "log", readOrdering }, { "n", readLong }, { "str", readString }, { "a", readArray },
      { "s", resumeSeries }, { "n", resumeLong }, { "str", resumeString }, { "a", resumeArray }
    };
    const std::vector<uint64_t> outside = offsetsOutside(fname);

    for (const auto& u : uses) {
      size_t at = storedBinding(fname, u.first).boffset;

      // as written, the file is read and resumed without complaint
      EXPECT_TRUE(!rejectsWith(fname, at, readWord(fname, at), u.second));

      for (uint64_t bad : outside) {
        EXPECT_TRUE(rejectsWith(fname, at, bad, u.second));
      }
    }

    // an ordering is a series of (series, offset) pairs, and each offset is
    // where the value written at that point is: the second word of an entry
    size_t logNode  = readWord(fname, storedBinding(fname, "log").offset);
    size_t logBatch = readWord(fname, logNode + sizeof(uint64_t));
    for (uint64_t bad : outside) {
      EXPECT_TRUE(rejectsWith(fname, logBatch + 2*sizeof(uint64_t), bad, readOrdering));
    }

    // a writer resuming a series walks the same nodes that a reader does, to
    // the last batch with room in it: here node 1 is full and node 2 is not
    size_t node1 = readWord(fname, storedBinding(fname, "s").offset);
    size_t node2 = readWord(fname, node1 + 2*sizeof(uint64_t));
    for (uint64_t bad : outside) {
      EXPECT_TRUE(rejectsWith(fname, node1 + 2*sizeof(uint64_t), bad, resumeSeries));
      EXPECT_TRUE(rejectsWith(fname, node2 + sizeof(uint64_t), bad, resumeSeries));
    }

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CorruptArrayLengthsAreRejected) {
  // an array's stored length decides how much is mapped for it: one that the
  // file cannot hold, and two whose byte count wraps -- to nothing, so that
  // nothing was mapped and the array was returned anyway, and to two words, so
  // that the array returned was far shorter than its length says
  std::string fname = mkFName();
  try {
    {
      fregion::writer w(fname);
      w.defineArray<int64_t>("a", 8)->data[0] = 7;
    }

    FileUse readArray = [](const std::string& f) {
      fregion::reader r(f);
      const auto* a = r.arrayDefinition<int64_t>("a");
      if (a->size != 8 || a->data[0] != 7) { throw std::logic_error("wrong array"); }
    };
    FileUse resumeArray = [](const std::string& f) { fregion::writer w(f); w.defineArray<int64_t>("a", 8)->data[0] = 8; };

    size_t alen = storedBinding(fname, "a").offset;
    EXPECT_EQ(readWord(fname, alen), uint64_t(8));
    EXPECT_TRUE(!rejectsWith(fname, alen, 8, readArray));
    EXPECT_TRUE(!rejectsWith(fname, alen, 8, resumeArray));

    for (uint64_t bad : { uint64_t(1) << 40, (uint64_t(1) << 61) - 1, (uint64_t(1) << 61) + 1 }) {
      EXPECT_TRUE(rejectsWith(fname, alen, bad, readArray));
      EXPECT_TRUE(rejectsWith(fname, alen, bad, resumeArray));
    }

    // an array is still refused when it is not as long as the writer expects
    // (it is mapped at the length it was stored with before the two are compared)
    EXPECT_TRUE(rejectsWith(fname, alen, 8, [](const std::string& f) { fregion::writer w(f); w.defineArray<int64_t>("a", 4); }));
    EXPECT_TRUE(rejectsWith(fname, alen, 8, [](const std::string& f) { fregion::writer w(f); w.defineArray<int64_t>("a", size_t(1) << 40); }));

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CyclicSeriesLinksStopAResumingWriter) {
  // a writer that picks a series up again walks its nodes to the last one,
  // and each link is a stored offset: a node that links to itself (or back to
  // an earlier node) has no last one, and the walk never ended
  std::string fname = mkFName();
  try {
    {
      fregion::writer w(fname);
      auto& s = w.series<int>("s", 4);
      for (int i = 0; i < 6; ++i) { s(100 + i); }
    }
    FileUse resumeSeries = [](const std::string& f) { fregion::writer w(f); w.series<int>("s", 4)(106); };

    size_t node1 = readWord(fname, storedBinding(fname, "s").offset);
    size_t node2 = readWord(fname, node1 + 2*sizeof(uint64_t));

    EXPECT_TRUE(!rejectsWith(fname, node1 + 2*sizeof(uint64_t), node2, resumeSeries));
    EXPECT_TRUE(rejectsWith(fname, node2 + 2*sizeof(uint64_t), node2, resumeSeries));
    EXPECT_TRUE(rejectsWith(fname, node2 + 2*sizeof(uint64_t), node1, resumeSeries));

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CorruptSkipListOffsetsAreRejected) {
  // a skip-list map is found through its binding, and its entries through the
  // file references that link one node to the next
  std::string fname = mkFName();
  try {
    {
      fregion::writer w(fname);
      slmap<int64_t, int64_t> m("m", w);
      m.insert(5, 50);
      m.insert(7, 70);
    }

    FileUse walk = [](const std::string& f) {
      fregion::writer w(f);
      slmap<int64_t, int64_t> m("m", w);
      size_t n = 0;
      for (auto i = m.begin(); i; ++i) { ++n; }
      if (n != 2 || m.size() != 2) { throw std::logic_error("wrong map size"); }
    };

    // the map is a count and then its root node, and a node starts with the
    // links out of it: how many there are, and then the link at each level
    fregion::binding b = storedBinding(fname, "m");
    size_t rootLink  = b.offset + 2*sizeof(uint64_t);
    size_t firstLink = readWord(fname, rootLink) + sizeof(uint64_t);

    EXPECT_TRUE(!rejectsWith(fname, b.boffset, b.offset, walk));

    for (uint64_t bad : offsetsOutside(fname)) {
      EXPECT_TRUE(rejectsWith(fname, b.boffset, bad, walk));
      EXPECT_TRUE(rejectsWith(fname, rootLink,  bad, walk));
      EXPECT_TRUE(rejectsWith(fname, firstLink, bad, walk));
    }

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, CorruptCompressedSeriesOffsetsAreRejected) {
  // a compressed series is reached the same way as a plain one: the binding
  // has the offset of the first node, each node has the offset of its batch
  // and of the next node, and a batch has the offsets of its model states and
  // of the first segment of its bits
  std::string fname = mkFName();
  try {
    {
      fregion::cwriter w(fname);
      auto& cs = w.series<int>("cs", 4);
      for (int i = 0; i < 6; ++i) { cs(i); }
    }

    FileUse read = [](const std::string& f) {
      fregion::creader r(f);
      auto& cs = r.series<int>("cs");
      int x = 0;
      size_t n = 0;
      while (cs.next(&x)) { ++n; }
      if (n != 6) { throw std::logic_error("wrong series length"); }
    };
    FileUse resume = [](const std::string& f) {
      fregion::cwriter w(f);
      w.series<int>("cs", 4)(6);
    };

    fregion::binding b = storedBinding(fname, "cs");
    size_t node1  = readWord(fname, b.offset);
    size_t batch1 = readWord(fname, node1 + sizeof(uint64_t));
    size_t node2  = readWord(fname, node1 + 2*sizeof(uint64_t));
    size_t batch2 = readWord(fname, node2 + sizeof(uint64_t));

    const size_t nodeBatch = sizeof(uint64_t), nodeNext = 2*sizeof(uint64_t);
    const size_t initModel = offsetof(fregion::cbatch, initModel), scratchModel = offsetof(fregion::cbatch, scratchModel), headBitBuffer = offsetof(fregion::cbatch, headBitBuffer);

    EXPECT_TRUE(!rejectsWith(fname, b.boffset, b.offset, read));
    EXPECT_TRUE(!rejectsWith(fname, b.boffset, b.offset, resume));

    for (uint64_t bad : offsetsOutside(fname)) {
      // a reader starts at the first batch
      EXPECT_TRUE(rejectsWith(fname, b.boffset,              bad, read));
      EXPECT_TRUE(rejectsWith(fname, node1 + nodeNext,       bad, read));
      EXPECT_TRUE(rejectsWith(fname, node1 + nodeBatch,      bad, read));
      EXPECT_TRUE(rejectsWith(fname, batch1 + initModel,     bad, read));
      EXPECT_TRUE(rejectsWith(fname, batch1 + headBitBuffer, bad, read));

      // and a resuming writer at the last
      EXPECT_TRUE(rejectsWith(fname, b.boffset,              bad, resume));
      EXPECT_TRUE(rejectsWith(fname, node1 + nodeNext,       bad, resume));
      EXPECT_TRUE(rejectsWith(fname, node2 + nodeBatch,      bad, resume));
      EXPECT_TRUE(rejectsWith(fname, batch2 + scratchModel,  bad, resume));
      EXPECT_TRUE(rejectsWith(fname, batch2 + headBitBuffer, bad, resume));
    }

    // batches and segments are read with atomic loads, and those fault on some machines if they're not aligned,
    // so an offset inside of the file has to be refused as well if it isn't
    const size_t segNext = offsetof(fregion::cbatchseg, nextRef);
    size_t seg1 = readWord(fname, batch1 + headBitBuffer);
    size_t seg2 = readWord(fname, batch2 + headBitBuffer);
    for (uint64_t by : {1, 2, 4, 7}) {
      EXPECT_TRUE(rejectsWith(fname, node1 + nodeBatch,      batch1 + by, read));
      EXPECT_TRUE(rejectsWith(fname, batch1 + headBitBuffer, seg1 + by,   read));
      EXPECT_TRUE(rejectsWith(fname, seg1 + segNext,         seg1 + by,   read));

      EXPECT_TRUE(rejectsWith(fname, node2 + nodeBatch,      batch2 + by, resume));
      EXPECT_TRUE(rejectsWith(fname, batch2 + headBitBuffer, seg2 + by,   resume));
      EXPECT_TRUE(rejectsWith(fname, seg2 + segNext,         seg2 + by,   resume));
    }
    EXPECT_TRUE(!rejectsWith(fname, b.boffset, b.offset, read));

#if !defined(__APPLE__)
    // a script reads the same file through lib/hobbes/db, and the same bits
    // (not on macOS: the refusal is thrown by a runtime function that JIT-compiled
    //  code calls, and the JIT's frames can't be unwound there -- see
    //  Arrays/newArrayRefusesALengthItCannotAllocate)
    FileUse script = [](const std::string& f) {
      cc rc;
      rc.define("cf", "inputFile :: (LoadFile \"" + f + "\" w) => w");
      if (rc.compileFn<size_t()>("size([x | x <- cf.cs])")() != 6) { throw std::logic_error("wrong series length"); }
    };
    EXPECT_TRUE(!rejectsWith(fname, b.boffset, b.offset, script));
    EXPECT_TRUE(rejectsWith(fname, batch1 + headBitBuffer, offsetsOutside(fname)[0], script));
#endif

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }

  // the series API in lib/hobbes/db resumes a compressed series the same way
  fname = mkFName();
  try {
    FileUse resume = [](const std::string& f) {
      writer w(f);
      series<Point> zs(&c(), &w, "zs", 4, StoredSeries::Compressed);
      Point p;
      p.x = 1;
      p.y = 2;
      zs(p);
    };
    resume(fname);

    fregion::binding b = storedBinding(fname, "zs");
    size_t node  = readWord(fname, b.offset);
    size_t batch = readWord(fname, node + sizeof(uint64_t));

    EXPECT_TRUE(!rejectsWith(fname, b.boffset, b.offset, resume));

    for (uint64_t bad : offsetsOutside(fname)) {
      EXPECT_TRUE(rejectsWith(fname, b.boffset, bad, resume));
      EXPECT_TRUE(rejectsWith(fname, batch + offsetof(fregion::cbatch, scratchModel), bad, resume));
    }
    EXPECT_TRUE(rejectsWith(fname, node + sizeof(uint64_t), batch + 4, resume));

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

#if !defined(__APPLE__)
// (not on macOS, see Arrays/newArrayRefusesALengthItCannotAllocate)
TEST(Storage, RefusedCompressedSeriesLeavesItsRegion) {
  // resuming a compressed series loads its stored model into a region that the
  // series owns; when the model is refused that region dies with the series,
  // and the thread must not still be allocating from it afterwards
  auto currentRegion = [] { size_t r = setThreadRegion(0); setThreadRegion(r); return r; };

  std::string fname = mkFName();
  try {
    FileUse resume = [](const std::string& f) {
      writer w(f);
      series<Point> zs(&c(), &w, "zs", 4, StoredSeries::Compressed);
    };
    resume(fname);

    size_t node  = readWord(fname, storedBinding(fname, "zs").offset);
    size_t batch = readWord(fname, node + sizeof(uint64_t));
    size_t model = readWord(fname, batch + offsetof(fregion::cbatch, scratchModel));

    // (a byte's model stores its 256 pending counts first, then its active frequencies:
    // this is the first of those, the one value checked after the region switch)
    size_t before = currentRegion();
    EXPECT_TRUE(rejectsWith(fname, model + 256*sizeof(fregion::arithn::freq), ~uint64_t(0), resume));
    EXPECT_EQ(currentRegion(), before);

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}
#endif

TEST(Storage, CyclicCompressedSeriesLinksAreRejected) {
  // the nodes of a compressed series and the bit segments of each batch are
  // linked lists in the file as well: a reader queues every node before it
  // reads any, and a resuming writer walks both lists to their ends, so links
  // that lead back to where they came from kept either going for good
  std::string fname = mkFName();
  try {
    {
      fregion::cwriter w(fname);
      auto& cs = w.series<int>("cs", 4);
      for (int i = 0; i < 6; ++i) { cs(i); }
    }

    FileUse read = [](const std::string& f) {
      fregion::creader r(f);
      auto& cs = r.series<int>("cs");
      int x = 0;
      size_t n = 0;
      while (cs.next(&x)) { ++n; }
      if (n != 6) { throw std::logic_error("wrong series length"); }
    };
    FileUse resume = [](const std::string& f) {
      fregion::cwriter w(f);
      w.series<int>("cs", 4)(6);
    };

    size_t node1  = readWord(fname, storedBinding(fname, "cs").offset);
    size_t node2  = readWord(fname, node1 + 2*sizeof(uint64_t));
    size_t batch2 = readWord(fname, node2 + sizeof(uint64_t));
    size_t seg    = readWord(fname, batch2 + offsetof(fregion::cbatch, headBitBuffer));

    const size_t nodeNext = 2*sizeof(uint64_t), segNext = offsetof(fregion::cbatchseg, nextRef);

    EXPECT_TRUE(!rejectsWith(fname, node1 + nodeNext, node2, read));
    EXPECT_TRUE(!rejectsWith(fname, node1 + nodeNext, node2, resume));
    EXPECT_EQ(readWord(fname, seg + segNext), uint64_t(0));

    for (size_t back : { node1, node2 }) {
      EXPECT_TRUE(rejectsWith(fname, node2 + nodeNext, back, read));
      EXPECT_TRUE(rejectsWith(fname, node2 + nodeNext, back, resume));
    }
    EXPECT_TRUE(rejectsWith(fname, seg + segNext, seg, resume));

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

TEST(Storage, QueueHeaderIsReadOnceAndChecked) {
  // readQueueHeader hands back a private copy of the segment's header, checked
  // as a whole. This part is deterministic: the copy carries the values the
  // segment held when it was taken, a later store to the segment does not
  // reach it, and a header that does not fit the segment is refused.
  TestQueueSegment s(64, 4, 16);
  storage::QueueConnection qc = storage::consumeQueue(s.name);

  const storage::ShQueueHeader h = storage::readQueueHeader(qc);
  EXPECT_EQ(h.valsz,  size_t(64));
  EXPECT_EQ(h.count,  size_t(4));
  EXPECT_EQ(h.metasz, size_t(16));

  s.header()->metasz = qc.datasz;
  EXPECT_EQ(h.metasz, size_t(16));
  EXPECT_EXCEPTION(storage::readQueueHeader(qc));

  // a reader made while the header was good keeps what it was given
  s.header()->metasz = 16;
  {
    storage::QueueConnection rqc = qc;
    rqc.shfd = -1; // a reader closes its descriptor, the segment still needs it
    storage::reader rd(rqc, storage::WaitPolicy::Spin);
    s.header()->metasz = qc.datasz;
    s.header()->count  = 0;
    EXPECT_EQ(reinterpret_cast<uintptr_t>(rd.config().wstate), reinterpret_cast<uintptr_t>(qc.data + s.metaLen));
    EXPECT_EQ(rd.config().count, size_t(4));
  }

  munmap(qc.data, qc.datasz);
  close(qc.shfd);
}

TEST(Storage, ReaderUsesTheQueueHeaderItChecked) {
  // The header stays in the shared segment after the reader has checked it,
  // and the producer can store to it at any time. The reader used to load
  // metasz, valsz and count from the segment once to check them and again to
  // use them, so a producer switching metasz between a value that passes and
  // one that does not could have the second load see the one that does not:
  // the control block (wait state, read and write index) was then placed
  // outside the mapping, and the reader stores to it. Every reader that comes
  // out of the constructor must have its control block inside the segment,
  // whatever the producer does to the header meanwhile. The pointer is only
  // compared, never followed, so this fails cleanly where the check is missing.
  //
  // This is a race, so it can only catch a regression by chance: whether the
  // old code loses it depends on the compiler keeping both loads and on the
  // two threads interleaving within the time allowed.
  TestQueueSegment s(64, 4, 16);
  storage::QueueConnection qc = storage::consumeQueue(s.name);

  std::atomic<bool> stop{false};
  std::thread producer([&s, &qc, &stop]() {
    volatile size_t* metasz = &s.header()->metasz;
    while (!stop) {
      *metasz = qc.datasz; // the control block would begin past the end of the segment
      *metasz = 16;        // as laid out
    }
  });

  storage::QueueConnection rqc = qc;
  rqc.shfd = -1; // a reader closes its descriptor, and many are made here

  const auto lo = reinterpret_cast<uintptr_t>(qc.data);
  const auto hi = lo + qc.datasz;
  size_t made = 0, outside = 0;
  const auto deadline = std::chrono::steady_clock::now() + std::chrono::milliseconds(250);
  while (made == 0 || std::chrono::steady_clock::now() < deadline) {
    try {
      storage::reader rd(rqc, storage::WaitPolicy::Spin);
      const auto at = reinterpret_cast<uintptr_t>(rd.config().wstate);
      ++made;
      if (at < lo || at >= hi) {
        ++outside;
      }
    } catch (std::exception&) {
      // the check saw the metasz that does not fit
    }
  }
  stop = true;
  producer.join();

  munmap(qc.data, qc.datasz);
  close(qc.shfd);

  EXPECT_EQ(outside, size_t(0));
}

TEST(Storage, WriterIgnoresAPoisonedSharedWriteIndex) {
  // The write index lives in the shared segment, which the peer -- and, with
  // the segment's 0666 permissions, any local user -- can overwrite with any
  // value. The producer must not derive its memcpy target from that word: a
  // poisoned wi used to steer the producer's own next write far outside the
  // queue (STRFR-434014, the writer counterpart of the reader index check).
  // The writer keeps its own copy of its position, so rewriting wi cannot move
  // where it writes.
  std::string name = "/hobbes-unittest-wq." + str::from(getpid());
  storage::bytes meta;
  const size_t valsz = 64, count = 4;
  storage::writer w(meta, name, valsz, count, storage::WaitPolicy::Spin);

  // a fresh writer's next value goes in slot 0, at the base of the data region
  uint8_t* slot0 = w.pollNext();
  EXPECT_TRUE(slot0 != nullptr);
  EXPECT_EQ(slot0, w.config().data);

  // a peer stores a wildly out-of-range value into the shared write index
  *w.config().writerIndex = 0x40000000;

  // the writer still hands out slot 0 from its private index -- not a pointer
  // 0x40000000 * valuesz outside the mapping, which is what re-reading the
  // shared word would have produced
  uint8_t* stillSlot0 = w.pollNext();
  EXPECT_EQ(stillSlot0, w.config().data);
}

TEST(Storage, TransactionReadsAtAnUnalignedOffset) {
  // A transaction's cursor sits wherever the preceding fields left it, so the
  // offset a multi-byte field is read from is whatever the peer's framing
  // makes it. read<T>() used to hand back a T* cast straight from that cursor
  // and callers dereferenced it, which is undefined at an offset that does not
  // suit T -- it faults outright where alignment is required, and sanitizers
  // report it elsewhere. Reading at a deliberately odd offset
  // exercises that: it is a plain pass here and an abort under the ASan/UBSan
  // builds before the fix.
  alignas(8) uint8_t buf[16] = {0};
  const uint32_t want = 0xDEADBEEFu;

  // place the value one byte past alignment, then read it back from there
  memcpy(buf + 1, &want, sizeof(want));

  storage::Transaction txn(buf, sizeof(buf));
  txn.skip(1);
  EXPECT_TRUE(txn.canRead(sizeof(uint32_t)));
  EXPECT_EQ(txn.read<uint32_t>(), want);

  // and the cursor advanced by exactly the field it read
  EXPECT_TRUE(txn.canRead(sizeof(buf) - 1 - sizeof(want)));
  EXPECT_TRUE(!txn.canRead(sizeof(buf)));
}

TEST(Storage, TransactionBlocksStayInsideTheFile) {
  // A transaction is copied out of its queue in blocks of up to 1024 bytes, to
  // a buffer that starts one size word into its file, and the producer decides
  // where each block starts: a page it publishes alone is copied alone, so the
  // write offset is a sum of the page byte counts it chose. The space check
  // left the size word out, so a full block starting 1025..1031 bytes before a
  // 1MB step of the file did not grow it and ran up to 7 bytes past the end:
  // a SIGBUS here, and a write into the next mapping where the file fills its
  // own (each 10MB).
  const size_t pageSize = 64 * 1024;
  const size_t valSize  = pageSize + sizeof(uint32_t);

  // a first page of 1016 bytes makes the last block before 1MB end exactly at
  // the end of the file, each byte more puts it one byte further past
  for (size_t first = 1016; first < 1024; ++first) {
    const std::string name = "/hobbes-unittest-txn." + str::from(getpid()) + "." + str::from(first);
    // the transaction's file: "." + name + ".txn", with '/' as '_'
    const std::string txnFile = "._" + name.substr(1) + ".txn";
    unlink(txnFile.c_str());

    storage::writer      w(storage::bytes(), name, valSize, 4, storage::WaitPolicy::Spin);
    storage::reader      rd(storage::consumeQueue(name), storage::WaitPolicy::Spin);
    storage::rpipe       p(&rd);
    storage::Transaction txn(name);

    // publish one page of n bytes and copy it out before the next one follows
    auto publish = [&](size_t n, uint8_t state) {
      uint8_t* page = w.next();
      memset(page, 'x', n);
      const uint32_t end = (static_cast<uint32_t>(state) << 24) | static_cast<uint32_t>(n);
      memcpy(page + pageSize, &end, sizeof(end));
      w.push();

      bool done = false;
      for (size_t i = 0; i < n; i += 1024) {
        done = txn.readToCompletion(p, 0, []{});
      }
      return done;
    };

    EXPECT_TRUE(!publish(first, PRIV_HSTORE_PAGE_STATE_CONT));
    for (size_t i = 0; i < 16; ++i) {
      EXPECT_TRUE(!publish(pageSize, PRIV_HSTORE_PAGE_STATE_CONT));
    }
    EXPECT_TRUE(publish(1024, PRIV_HSTORE_PAGE_STATE_COMMIT));
    EXPECT_EQ(txn.size(), first + 16 * pageSize + 1024);
    EXPECT_EQ(txn.ptr()[txn.size() - 1], static_cast<uint8_t>('x'));

    unlink(txnFile.c_str());
  }
}

TEST(Storage, TransactionBoundIsNotShared) {
  // A queue's reader keeps the transaction that it is putting together in a
  // file named for the queue, with the size of the transaction in the file's
  // first word, so a second Transaction made for the same queue maps the same
  // word. Reads used to be held to that word: when hog gave one queue two
  // readers and one of them cleared its transaction, the other was left with
  // a size below its read position, and 'size - position' wrapped to let any
  // length through. Each Transaction now holds reads to its own count of the
  // bytes that it has read in.
  const std::string name    = "/hobbes-unittest-txnb." + str::from(getpid());
  const std::string txnFile = "._" + name.substr(1) + ".txn";
  const size_t pageSize = 60;
  unlink(txnFile.c_str());

  storage::writer w(storage::bytes(), name, pageSize + sizeof(uint32_t), 4, storage::WaitPolicy::Spin);
  storage::reader rd(storage::consumeQueue(name), storage::WaitPolicy::Spin);
  storage::rpipe  p(&rd);

  // one committed transaction of 24 bytes in the queue
  const size_t n = 24;
  uint8_t* page = w.next();
  memset(page, 'x', n);
  const uint32_t end = (static_cast<uint32_t>(PRIV_HSTORE_PAGE_STATE_COMMIT) << 24) | static_cast<uint32_t>(n);
  memcpy(page + pageSize, &end, sizeof(end));
  w.push();

  // two transactions for that queue, over the one file
  storage::Transaction a(name);
  storage::Transaction b(name);
  unlink(txnFile.c_str());

  // a is part of the way through what it read in when b clears its own
  EXPECT_TRUE(a.readToCompletion(p, 0, []{}));
  a.skip(8);
  b.clear();

  EXPECT_EQ(a.size(), n);
  EXPECT_TRUE(a.canRead(n - 8));
  EXPECT_TRUE(!a.canRead(n - 8 + 1));
  EXPECT_TRUE(!a.canRead(size_t(1) << 61));

  // and a transaction over given bytes is held to those
  const uint8_t bytes[16] = {0};
  storage::Transaction c(bytes, sizeof(bytes));
  EXPECT_EQ(c.size(), sizeof(bytes));
  EXPECT_TRUE(c.canRead(sizeof(bytes)));
  EXPECT_TRUE(!c.canRead(sizeof(bytes) + 1));
}

// A queue's segment has a predictable name in a namespace that every account
// on the host shares, so its mode is all that decides who can read what a
// producer logs and who can write the queue's indices. The writer makes it for
// its own account alone unless it is asked to let its group in, and it never
// takes over a segment that is already there.
static mode_t queueSegmentMode(const std::string& name) {
  int fd = shm_open(name.c_str(), O_RDONLY, 0);
  if (fd < 0) {
    throw std::runtime_error("cannot open the segment '" + name + "': " + strerror(errno));
  }
  struct stat sb;
  const int r = fstat(fd, &sb);
  close(fd);
  if (r != 0) {
    throw std::runtime_error("cannot stat the segment '" + name + "'");
  }
  return sb.st_mode & 0777;
}

// run f with the process's umask set to m
template <typename F>
static void withUmask(mode_t m, F f) {
  const mode_t was = umask(m);
  try {
    f();
  } catch (...) {
    umask(was);
    throw;
  }
  umask(was);
}

namespace {
struct HStoreSocketDir {
  std::string path;

  HStoreSocketDir() {
    char name[] = "/tmp/hobbes-hstore-XXXXXX";
    if (mkdtemp(name) == nullptr) {
      throw std::runtime_error("Failed to create hstore test directory");
    }
    path = name;
  }

  ~HStoreSocketDir() {
    std::error_code ignored;
    std::filesystem::remove_all(path, ignored);
  }
};
}

TEST(Storage, HStoreOwnerRegistrationUsesPrivateDirectoryAndSocket) {
  HStoreSocketDir base;
  const auto access = storage::SharedMemAccess::Owner;
  const auto dir = base.path + "/hobbes-" + std::to_string(geteuid());
  const auto path = dir + "/hstore.test.sk";

  for (mode_t mask : {0777, 0}) {
    withUmask(mask, [&] {
      FdCloser listener(storage::makeGroupHost("test", base.path, access));
      struct stat sb;
      EXPECT_EQ(lstat(dir.c_str(), &sb), 0);
      EXPECT_EQ(sb.st_uid, geteuid());
      EXPECT_EQ(sb.st_mode & 07777, static_cast<mode_t>(0700));
      EXPECT_EQ(lstat(path.c_str(), &sb), 0);
      EXPECT_TRUE(S_ISSOCK(sb.st_mode));
      EXPECT_EQ(sb.st_mode & 07777, static_cast<mode_t>(0600));

      FdCloser producer(storage::connectGroupHost("test", base.path, access));
      FdCloser collector(accept(listener.fd, nullptr, nullptr));
      EXPECT_TRUE(collector.fd >= 0);
      EXPECT_EQ(storage::localPeerUid(collector.fd), geteuid());
      uint32_t version = 0;
      storage::mqread(collector.fd, reinterpret_cast<uint8_t*>(&version), sizeof(version));
      EXPECT_EQ(version, HSTORE_VERSION);

      const uid_t wrongUid = geteuid() == 0 ? 1 : 0;
      EXPECT_EXCEPTION_MSG(storage::mqconnect(path, wrongUid), std::runtime_error, "peer does not own its directory");
    });
  }
  EXPECT_EQ(chmod(dir.c_str(), 0777), 0);
  EXPECT_EXCEPTION(storage::makeGroupHost("test", base.path, access));
  EXPECT_EXCEPTION(storage::connectGroupHost("test", base.path, access));
}

TEST(Storage, HStoreGroupRequiresRestrictedDirectory) {
  HStoreSocketDir base;
  const auto access = storage::SharedMemAccess::Group;
  EXPECT_EQ(chown(base.path.c_str(), static_cast<uid_t>(-1), getegid()), 0);
  EXPECT_EQ(chmod(base.path.c_str(), 0770), 0);
  EXPECT_EXCEPTION_MSG(storage::makeGroupHost("test", base.path, access), std::runtime_error, "group-traversable");

  EXPECT_EQ(chmod(base.path.c_str(), 0750), 0);
  FdCloser listener(storage::makeGroupHost("test", base.path, access));
  struct stat sb;
  EXPECT_EQ(lstat((base.path + "/hstore.test.sk").c_str(), &sb), 0);
  EXPECT_EQ(sb.st_mode & 07777, static_cast<mode_t>(0660));
  EXPECT_EQ(sb.st_gid, getegid());
  FdCloser producer(storage::connectGroupHost("test", base.path, access));
  FdCloser collector(accept(listener.fd, nullptr, nullptr));
  EXPECT_TRUE(collector.fd >= 0);
  EXPECT_EQ(storage::localPeerUid(collector.fd), geteuid());
}

TEST(Storage, HStoreRegistrationRequiresQueueOwnershipAndMode) {
  const auto access = storage::SharedMemAccess::Owner;
  const std::string name = "/hstore-auth." + std::to_string(getpid());
  storage::writer writer(storage::bytes(), name, 64, 4, storage::WaitPolicy::Spin, access);
  const uid_t wrongUid = geteuid() == 0 ? 1 : 0;
  EXPECT_EXCEPTION_MSG(storage::consumeQueue(name, wrongUid, access), std::runtime_error, "registering peer");
  EXPECT_EXCEPTION_MSG(storage::consumeQueue(name, geteuid(), storage::SharedMemAccess::Group),
                       std::runtime_error, "access mode");
  auto queue = storage::consumeQueue(name, geteuid(), access);
  munmap(queue.data, queue.datasz);
  close(queue.shfd);
}

TEST(Storage, AQueueSegmentIsOpenToItsOwnerOnly) {
  const std::string name = "/hobbes-unittest-own." + str::from(getpid());

  // whatever the umask would have let through, or taken from the owner
  for (mode_t m : {static_cast<mode_t>(0), static_cast<mode_t>(002), static_cast<mode_t>(022), static_cast<mode_t>(0777)}) {
    withUmask(m, [&] {
      storage::writer w(storage::bytes(), name, 64, 4, storage::WaitPolicy::Spin, storage::SharedMemAccess::Owner);
      EXPECT_EQ(queueSegmentMode(name), static_cast<mode_t>(0600));

      // and its own account still consumes it
      storage::QueueConnection qc = storage::consumeQueue(name);
      munmap(qc.data, qc.datasz);
      close(qc.shfd);
    });
  }
}

TEST(Storage, AQueueSegmentIsSharedWithItsGroupOnlyOnRequest) {
  const std::string name = "/hobbes-unittest-grp." + str::from(getpid());

  withUmask(0, [&] {
    storage::writer w(storage::bytes(), name, 64, 4, storage::WaitPolicy::Spin, storage::SharedMemAccess::Group);
    EXPECT_EQ(queueSegmentMode(name), static_cast<mode_t>(0660));
  });
  // a request for the group is not undone by a umask that would take it away
  for (mode_t m : {static_cast<mode_t>(022), static_cast<mode_t>(077)}) {
    withUmask(m, [&] {
      storage::writer w(storage::bytes(), name, 64, 4, storage::WaitPolicy::Spin, storage::SharedMemAccess::Group);
      EXPECT_EQ(queueSegmentMode(name), static_cast<mode_t>(0660));
    });
  }
}

// closes a descriptor and removes a segment's name when a test is done with them
struct TestSegmentName {
  std::string name;
  int         fd = -1;
  explicit TestSegmentName(const std::string& n) : name(n) { shm_unlink(n.c_str()); }
  ~TestSegmentName() {
    if (this->fd >= 0) { close(this->fd); }
    shm_unlink(this->name.c_str());
  }
};

TEST(Storage, AQueueWriterReplacesASegmentLeftUnderItsName) {
  // a segment left behind under the writer's name, open to everybody
  TestSegmentName old("/hobbes-unittest-old." + str::from(getpid()));
  withUmask(0, [&] { old.fd = shm_open(old.name.c_str(), O_RDWR | O_CREAT, 0666); });
  EXPECT_TRUE(old.fd >= 0);
  EXPECT_EQ(queueSegmentMode(old.name), static_cast<mode_t>(0666));

  storage::writer w(storage::bytes(), old.name, 64, 4, storage::WaitPolicy::Spin, storage::SharedMemAccess::Owner);

  // the writer has a segment of its own, not that one: the old one is still
  // empty, and the name now leads to one that only its owner can open
  struct stat sb;
  EXPECT_EQ(fstat(old.fd, &sb), 0);
  EXPECT_EQ(sb.st_size, static_cast<off_t>(0));
  EXPECT_EQ(queueSegmentMode(old.name), static_cast<mode_t>(0600));
}

// The writer removes what its own account left under its name, which is all
// it can remove. What makes its segment is refused by one that is still there
// -- as another account's would be -- and leaves that one as it was.
TEST(Storage, AQueueSegmentThatExistsIsNotTakenOver) {
  TestSegmentName theirs("/hobbes-unittest-exc." + str::from(getpid()));
  withUmask(0, [&] { theirs.fd = shm_open(theirs.name.c_str(), O_RDWR | O_CREAT, 0666); });
  EXPECT_TRUE(theirs.fd >= 0);

  for (auto a : {storage::SharedMemAccess::Owner, storage::SharedMemAccess::Group}) {
    bool refused = false;
    try {
      close(storage::createSharedMem(theirs.name, a));
    } catch (std::exception& ex) {
      refused = std::string(ex.what()).find("exists") != std::string::npos;
    }
    EXPECT_TRUE(refused);
    EXPECT_EQ(queueSegmentMode(theirs.name), static_cast<mode_t>(0666));
  }
}

TEST(Storage, QueueSegmentAccessIsReadFromTheEnvironment) {
  const char* var = "HOBBES_STORE_SHM_ACCESS";

  // put the variable back however this test ends, so that a failure here is
  // not followed by every later writer refusing a value this test left
  struct Restore {
    const char* var;
    bool        had;
    std::string saved;
    explicit Restore(const char* v) : var(v), had(getenv(v) != nullptr), saved(had ? getenv(v) : "") { }
    ~Restore() {
      if (this->had) {
        setenv(this->var, this->saved.c_str(), 1);
      } else {
        unsetenv(this->var);
      }
    }
  } restore(var);

  unsetenv(var);
  EXPECT_TRUE(storage::sharedMemAccess() == storage::SharedMemAccess::Owner);
  setenv(var, "", 1);
  EXPECT_TRUE(storage::sharedMemAccess() == storage::SharedMemAccess::Owner);
  setenv(var, "owner", 1);
  EXPECT_TRUE(storage::sharedMemAccess() == storage::SharedMemAccess::Owner);
  setenv(var, "group", 1);
  EXPECT_TRUE(storage::sharedMemAccess() == storage::SharedMemAccess::Group);

  // nothing asks for every account, and a value that is not understood is an
  // error rather than a guess
  for (const char* v : {"world", "all", "0666", "Group", "group "}) {
    setenv(var, v, 1);
    bool refused = false;
    try {
      storage::sharedMemAccess();
    } catch (std::exception&) {
      refused = true;
    }
    EXPECT_TRUE(refused);
  }

  // and it is what a writer goes by when it is not told otherwise
  const std::string name = "/hobbes-unittest-env." + str::from(getpid());
  withUmask(0, [&] {
    setenv(var, "group", 1);
    {
      storage::writer w(storage::bytes(), name, 64, 4, storage::WaitPolicy::Spin);
      EXPECT_EQ(queueSegmentMode(name), static_cast<mode_t>(0660));
    }
    unsetenv(var);
    {
      storage::writer w(storage::bytes(), name, 64, 4, storage::WaitPolicy::Spin);
      EXPECT_EQ(queueSegmentMode(name), static_cast<mode_t>(0600));
    }
  });
}

// hog refuses a statement whose type is not a description of plain data
// (whyNotPlainData in lang/type.H: hidden members, file references, functions,
// ...), because it reads a producer's bytes by that type. That must not get in
// the way of anything that a producer made with this header describes.
DEFINE_HSTORE_STRUCT(
  PlainDataStruct,
  (int,                      x),
  (std::string,              y),
  (std::vector<double>,      z)
);

template <typename ... Ts>
  static MonoTypePtr producedStatementType() {
    hobbes::storage::bytes enc;
    hobbes::storage::makeTyDescF<hobbes::storage::hstore_payload_types<Ts...>>(&enc, nullptr);
    return decode(enc);
  }

TEST(Storage, WhatAProducerDescribesIsPlainData) {
  EXPECT_EQ(whyNotPlainData(producedStatementType<>()), "");
  EXPECT_EQ(whyNotPlainData(producedStatementType<int>()), "");
  EXPECT_EQ(whyNotPlainData(producedStatementType<int, double, const char*, std::string>()), "");
  EXPECT_EQ(whyNotPlainData(producedStatementType<std::vector<int>, std::vector<std::string>, std::vector<bool>>()), "");
  EXPECT_EQ(whyNotPlainData(producedStatementType<std::array<int, 4>, FRStrArr>()), "");
  EXPECT_EQ(whyNotPlainData(producedStatementType<std::pair<int, std::string>, std::tuple<char, short, int64_t>>()), "");
  EXPECT_EQ(whyNotPlainData(producedStatementType<hobbes::variant<int, std::string>, std::vector<hobbes::variant<char, double>>>()), "");
  EXPECT_EQ(whyNotPlainData(producedStatementType<Food, Vehicle, IntOrDouble>()), "");
  EXPECT_EQ(whyNotPlainData(producedStatementType<FRTest, MyStruct, std::vector<MyStruct>>()), "");
  EXPECT_EQ(whyNotPlainData(producedStatementType<PlainDataStruct, std::vector<PlainDataStruct>>()), "");
  EXPECT_EQ(whyNotPlainData(producedStatementType<hobbes::datetimeT, hobbes::timespanT>()), "");

  // (and the description of a variant numbers its constructors apart, or decode would have refused it)
  EXPECT_TRUE(is<Record>(producedStatementType<Vehicle, MyColor>()) != nullptr);
}

// the C++ types named in the types of everything that a new compiler binds
struct OpaqueNamesF : public walkTy {
  std::set<std::string>* names;
  explicit OpaqueNamesF(std::set<std::string>* names) : names(names) { }
  UnitV with(const OpaquePtr* v) const override { this->names->insert(v->name()); return unitv; }
};

// a C++ type that a function of this library takes is one whose bytes the
// library reads its own way, so no file can be let supply them. The types
// refused are listed by name (namesNeverStoredInPlace, in db/file.C), and this fails if
// a function is bound over another without its name being added there.
TEST(Storage, NoTypeThatTheLibraryTakesApartIsLoaded) {
  cc fresh;
  std::set<std::string> names;
  for (const auto& b : fresh.typeEnv()->typeEnvTable()) {
    const QualTypePtr qt = b.second->instantiate();
    switchOf(qt->monoType(), OpaqueNamesF(&names));
    // (a parameter of a class type is a variable, constrained to be a subtype of it)
    for (const auto& ct : qt->constraints()) {
      for (const auto& t : ct->arguments()) {
        switchOf(t, OpaqueNamesF(&names));
      }
    }
  }

  // (that the names are found at all)
  EXPECT_TRUE(names.count("std::string") == 1);
  EXPECT_TRUE(names.count("std::string_view") == 1);
  EXPECT_TRUE(names.count("char") == 1);

  std::string storable;
  for (const auto& n : names) {
    if (isStorableType(tuplety(list(OpaquePtr::make(n, 8, true))))) {
      storable += " " + n;
    }
  }
  EXPECT_EQ(storable, "");
}

// what a function bound over a pointer to a number, a character or nothing in
// particular has in its type: the name of that C++ type, as a type known only
// by address, with the qualifiers of what is pointed to where the pointer is
// to a pointer ('const char**' is a <char const>).
//
// Where lift<T> makes a primitive of the type, no value is stored under that
// name, so a file that says it has one stored in place is refused, whether or
// not a function is bound over a pointer to it yet: an application binds its
// own. The other arithmetic types (int8_t, wchar_t and long double among them)
// have no primitive: writer::define<T> stores one in place under its C++ name,
// and a file that has one loads as it did.
template <typename T>
  void pointedToAs(cc& c, std::set<std::string>* names) {
    for (const auto& t : {lift<const T*>::type(c), lift<T**>::type(c), lift<const T**>::type(c), lift<const T* const*>::type(c), lift<volatile T*>::type(c), lift<const volatile T**>::type(c)}) {
      if (const OpaquePtr* p = is<OpaquePtr>(t)) {
        names->insert(p->name());
      }
    }
  }
template <typename T>
  void arithmeticTypeNames(cc& c, std::set<std::string>* onlyPointedTo, MonoTypes* storedInPlace) {
    const MonoTypePtr stored = lift<T, true>::type(c);
    if (is<OpaquePtr>(stored) != nullptr) {
      storedInPlace->push_back(stored);
    } else {
      EXPECT_TRUE(is<Prim>(stored) != nullptr);
      pointedToAs<T>(c, onlyPointedTo);
    }
  }
template <typename... Ts>
  void arithmeticTypesNames(cc& c, std::set<std::string>* onlyPointedTo, MonoTypes* storedInPlace) {
    (arithmeticTypeNames<Ts>(c, onlyPointedTo, storedInPlace), ...);
  }

TEST(Storage, NoPrimitiveIsLoadedAsACppType) {
  cc c;
  std::set<std::string> names;
  MonoTypes             storedInPlace;
  arithmeticTypesNames<
    bool, char, signed char, unsigned char, wchar_t, char16_t, char32_t,
    short, unsigned short, int, unsigned int, long, unsigned long, long long, unsigned long long,
    float, double, long double
  >(c, &names, &storedInPlace);
  pointedToAs<void>(c, &names);

  // (an int128 is a primitive too, but not every C++ runtime can say what a
  //  pointer to one is called: this is what the demangler calls it)
  EXPECT_TRUE(is<Prim>(lift<int128_t, true>::type(c)) != nullptr);
  names.insert("__int128");
  names.insert("__int128 const");

  // a std::string is known by one name however it is pointed to, but what a
  // pointer to a pointer points to has the name that the demangler gives it
  pointedToAs<std::string>(c, &names);
  pointedToAs<std::string_view>(c, &names);

  // (that pointers to them are known by these names at all)
  for (const char* n : {"char", "char const", "double", "double const", "void", "void const", "int volatile", "std::string", "std::string_view"}) {
    EXPECT_TRUE(names.count(n) == 1);
  }
  EXPECT_TRUE(names.size() >= 40);

  std::string storable;
  for (const auto& n : names) {
    if (isStorableType(tuplety(list(OpaquePtr::make(n, 8, true))))) {
      storable += " <" + n + ">";
    }
  }
  EXPECT_EQ(storable, "");

  // (int8_t, wchar_t and long double at least)
  EXPECT_TRUE(storedInPlace.size() >= 3);
  std::string refused;
  for (const auto& t : storedInPlace) {
    if (!isStorableType(tuplety(list(t, primty("long"))))) {
      refused += " " + show(t);
    }
  }
  EXPECT_EQ(refused, "");
}

// a stored value is loaded by handing out the bytes of the file as a value of
// its type, and that type is read out of the file as well: in a log written by
// hog, it is the type that a producer declared for its statement. A function, a
// closure, an array inside of a value, ... is an address in the memory of one
// process, nothing stores one, and with such a type the bytes of the file would
// be called or followed by whoever loads them. A file reference is stored as an
// offset whatever it refers to (hog accepted 'T@?' for any T, and logs that
// have one are still about), so what it refers to has to be a type of stored
// values when the reference is loaded.
TEST(Storage, OnlyTypesOfStoredValuesAreLoaded) {
  MonoTypePtr lng    = primty("long");
  MonoTypePtr chars  = arrayty(primty("char"));
  MonoTypePtr fn     = functy(list(primty("int")), primty("int"));
  MonoTypePtr stream = Recursive::make("x", closty(primty("unit"), tuplety(list(primty("int"), tvar("x"))))); // 'stream int' in streams.hob
  MonoTypePtr file   = tapp(primty("file"), list(tlong(1), primty("unit")));

  // what files hold
  MonoTypes stored;
  stored.push_back(lng);
  stored.push_back(chars);
  stored.push_back(darrayty(lng));
  stored.push_back(arrayty(lng, 4));
  stored.push_back(primty("datetime", lng));
  stored.push_back(tuplety(list(primty("int"), fileRefTy(chars), fileRefTy(stream)))); // (a reference is an offset, whatever it refers to)
  stored.push_back(sumtype(primty("unit"), fileRefTy(arrayty(chars))));
  stored.push_back(arrayty(tuplety(list(lng, fileRefTy(chars)))));
  stored.push_back(storedListOf(lng));
  stored.push_back(storedStreamOf(tuplety(list(lng, fileRefTy(chars))), 10));
  stored.push_back(tuplety(list(lng, OpaquePtr::make("Blob", 16, true)))); // (a C++ object stored in place, as writer::define<T> stores any T)
  stored.push_back(tuplety(list(lift<int8_t, true>::type(nulltdb), lng)));  // (and a number that has no primitive is one of those)
  stored.push_back(tuplety(list(lift<wchar_t, true>::type(nulltdb), primty("int"))));

  // what only memory holds
  MonoTypes unstored;
  unstored.push_back(fn);
  unstored.push_back(stream);
  unstored.push_back(file);
  unstored.push_back(arrayty(chars));
  unstored.push_back(darrayty(chars));
  unstored.push_back(arrayty(fn, 4));
  unstored.push_back(primty("datetime", fn));
  unstored.push_back(tuplety(list(primty("int"), chars)));
  unstored.push_back(sumtype(primty("unit"), stream));
  unstored.push_back(arrayty(tuplety(list(lng, fn))));
  unstored.push_back(Recursive::make("x", sumtype(primty("unit"), tuplety(list(lng, tvar("x"))))));

  // a C++ object that is known by address, and ones that say they are stored
  // in place but that the library's own functions take apart (as pointers, as
  // a string that ends somewhere, or as the state of a reader or writer)
  unstored.push_back(tuplety(list(lng, OpaquePtr::make("Blob", 0, false))));
  unstored.push_back(tuplety(list(lift<std::string, true>::type(nulltdb))));
  unstored.push_back(arrayty(tuplety(list(OpaquePtr::make("std::string", 8, true)))));
  unstored.push_back(tuplety(list(lift<std::string_view, true>::type(nulltdb))));
  unstored.push_back(arrayty(tuplety(list(OpaquePtr::make("std::string_view", 1, true)))));
  unstored.push_back(tuplety(list(OpaquePtr::make("char", 8, true), lng)));
  unstored.push_back(tuplety(list(OpaquePtr::make("unsigned char", 8, true))));
  unstored.push_back(tuplety(list(OpaquePtr::make("unsigned int", 8, true))));
  unstored.push_back(tuplety(list(OpaquePtr::make("double", 8, true))));
  unstored.push_back(tuplety(list(lng, OpaquePtr::make("void", 8, true))));
  unstored.push_back(tuplety(list(OpaquePtr::make("char const", 8, true)))); // (what a 'const char**' points to)
  unstored.push_back(tuplety(list(OpaquePtr::make("void const", 8, true))));
  unstored.push_back(tuplety(list(OpaquePtr::make("int volatile", 8, true))));
  unstored.push_back(tuplety(list(OpaquePtr::make(str::demangle<std::string>() + " const", 8, true))));
  unstored.push_back(tuplety(list(OpaquePtr::make("hobbes::UCReader", 8, true))));
  unstored.push_back(tuplety(list(OpaquePtr::make("hobbes::UCWriter", 8, true))));
  unstored.push_back(tuplety(list(OpaquePtr::make("hobbes::DynDModel0", 8, true))));

  // a darray is loaded as an array of its argument, by its name, whatever
  // array a type says that it stands for. (A description in a file can't say
  // another: decode refuses it, so such a file's bindings are not read at all.)
  MonoTypes mismatched;
  mismatched.push_back(tapp(primty("darray", tabs(str::strings("x"), arrayty(lng))), list(stream)));
  mismatched.push_back(tapp(primty("darray", tabs(str::strings("x"), arrayty(fn))), list(lng)));
  for (const auto& m : mismatched) {
    EXPECT_FALSE(isStorableType(m));
    std::vector<unsigned char> enc;
    encode(m, &enc);
    EXPECT_EXCEPTION_MSG(decode(enc), std::runtime_error, "'darray'");
  }

  std::string fname = mkFName();
  try {
    {
      writer w(fname);
      for (size_t i = 0; i < stored.size(); ++i) {
        w.unsafeDefine("s" + str::from(i), stored[i]);
        w.unsafeDefine("sr" + str::from(i), fileRefTy(stored[i]));
      }
      for (size_t i = 0; i < unstored.size(); ++i) {
        w.unsafeDefine("u" + str::from(i), unstored[i]);
        w.unsafeDefine("ur" + str::from(i), fileRefTy(unstored[i]));
      }
    }

    cc rc;
    rc.define("f", "inputFile :: (LoadFile \"" + fname + "\" w) => w");

    for (size_t i = 0; i < stored.size(); ++i) {
      EXPECT_TRUE(isStorableType(stored[i]));
      rc.compileFn<void()>("let x = f.s" + str::from(i) + " in ()");
      rc.compileFn<void()>("let x = load(f.sr" + str::from(i) + ") in ()");
    }
    for (size_t i = 0; i < unstored.size(); ++i) {
      EXPECT_FALSE(isStorableType(unstored[i]));
      rc.compileFn<void()>("let x = f.ur" + str::from(i) + " in ()"); // the reference itself can be read
      EXPECT_EXCEPTION_MSG(rc.compileFn<void()>("let x = f.u" + str::from(i) + " in ()"), std::exception, "Not a type of stored values");
      EXPECT_EXCEPTION_MSG(rc.compileFn<void()>("let x = load(f.ur" + str::from(i) + ") in ()"), std::exception, "Not a type of stored values");
    }

    // what hi does with a series of a log: printing a reference loads it, and
    // printing a stream calls it
    EXPECT_EXCEPTION_MSG(rc.compileFn<void()>("print(f.ur1)"), std::exception, "Not a type of stored values");

    // and a reference that is made to a type is loaded as that type
    rc.compileFn<void()>("let x = pload(f, unsafeCast(0L) :: [char]@?) in ()");
    EXPECT_EXCEPTION_MSG(rc.compileFn<void()>("let x = pload(f, unsafeCast(0L) :: (int -> int)@?) in ()"), std::exception, "Not a type of stored values");

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// where a file's types say there is a bool, its bytes can be anything
TEST(Storage, StoredBoolIsItsLowBit) {
  std::string fname = mkFName();
  try {
    {
      writer w(fname);
      *reinterpret_cast<uint8_t*>(w.unsafeDefine("top", primty("bool"))) = 0xff;
      *reinterpret_cast<uint64_t*>(w.unsafeDefine("ref", fileRefTy(primty("bool")))) = w.unsafeLookupOffset("top", primty("bool"));
    }

    cc rc;
    rc.define("f", "inputFile :: (LoadFile \"" + fname + "\" w) => w");

    EXPECT_EQ(rc.compileFn<long()>("if f.top then 1L else 0L")(), 1L);
    EXPECT_EQ(rc.compileFn<long()>("if load(f.ref) then 1L else 0L")(), 1L);
    EXPECT_EQ(rc.compileFn<long()>("if pload(f, unsafeCast(f.ref)) then 1L else 0L")(), 1L);

    unlink(fname.c_str());
  } catch (...) {
    unlink(fname.c_str());
    throw;
  }
}

// Resolving a (LoadFile "path" t) constraint for an outputFile-shaped t
// (i.e. compiling a use of 'outputFile') creates/truncates the file at
// "path" as a side effect of type-checking, not evaluation -- merely
// type-checking untrusted text carrying such an annotation touches the
// filesystem before any decision to evaluate it. Denied unless the
// embedding cc opts in with an exact-match allowlist of paths.
TEST(Storage, LoadFileWriteConstraintDeniedByDefault) {
  std::string fname = mkFName();
  unlink(fname.c_str());

  hobbes::cc client;
  bool threw = false;
  try {
    client.compileFn<void()>("let x = (outputFile :: (LoadFile \"" + fname + "\" w) => w) in ()");
  } catch (std::exception& ex) {
    threw = true;
    EXPECT_TRUE(std::string(ex.what()).find("LoadFile constraint rejected") != std::string::npos);
  }
  EXPECT_TRUE(threw);
  EXPECT_TRUE(access(fname.c_str(), F_OK) != 0); // the file must not have been created
}

// A (LoadFile "path" t) constraint whose file cannot be opened must fail the
// same way every time it is asked. The loaded-file cache used to make the
// entry before opening the file, so a failed open left an empty entry that
// the next constraint naming the same path found and unified against, and
// the second attempt crashed instead of reporting the missing file again.
// (Found by fuzz-typecheck-expr on the seed corpus.)
TEST(Storage, LoadFileMissingFileFailsRepeatably) {
  std::string fname = mkFName();
  unlink(fname.c_str());

  hobbes::cc client;
  for (int i = 0; i < 2; ++i) {
    EXPECT_EXCEPTION_MSG(client.unsweetenExpression(client.readExpr("inputFile :: (LoadFile \"" + fname + "\" w) => w")), std::exception, "Unable to open");
  }
  // a differently-named type variable resolves to the same cache entry
  EXPECT_EXCEPTION_MSG(client.unsweetenExpression(client.readExpr("inputFile :: (LoadFile \"" + fname + "\" x) => x")), std::exception, "Unable to open");
}

TEST(Storage, LoadFileWriteConstraintAllowedWithExactAllowlist) {
  std::string fname = mkFName();
  unlink(fname.c_str());

  hobbes::cc client;
  client.enableFileWrites({fname});
  // must not throw: the exact allowlisted path is permitted to be opened for writing
  client.compileFn<void()>("let x = (outputFile :: (LoadFile \"" + fname + "\" w) => w) in ()")();
  EXPECT_TRUE(access(fname.c_str(), F_OK) == 0); // the allowlisted write did create the file

  unlink(fname.c_str());
}

TEST(Storage, LoadFileWriteConstraintAllowlistIsPathSpecific) {
  // negative control: opting in for one path must not open the gate for every path
  std::string allowedName = mkFName();
  std::string otherName   = mkFName();
  unlink(allowedName.c_str());
  unlink(otherName.c_str());

  hobbes::cc client;
  client.enableFileWrites({allowedName});
  bool threw = false;
  try {
    client.compileFn<void()>("let x = (outputFile :: (LoadFile \"" + otherName + "\" w) => w) in ()");
  } catch (std::exception& ex) {
    threw = true;
    EXPECT_TRUE(std::string(ex.what()).find("LoadFile constraint rejected") != std::string::npos);
  }
  EXPECT_TRUE(threw);
  EXPECT_TRUE(access(otherName.c_str(), F_OK) != 0);
}

// how many descriptors this process has open
static size_t openDescriptorCount() {
  struct rlimit lim;
  long          maxfd = (::getrlimit(RLIMIT_NOFILE, &lim) == 0 && lim.rlim_cur != RLIM_INFINITY) ? static_cast<long>(lim.rlim_cur) : 65536;
  size_t        n     = 0;
  for (long fd = 0; fd < std::min<long>(maxfd, 65536); ++fd) {
    if (::fcntl(static_cast<int>(fd), F_GETFD) != -1) {
      ++n;
    }
  }
  return n;
}

// A persistent transaction opens its file and then sizes and maps it. When
// the second step failed, the constructor threw with the descriptor still
// open, and no destructor runs for an object that was never made. A named
// pipe stands in for a file that can be opened but not sized: nothing is
// exhausted to make the step fail.
TEST(Storage, TransactionClosesItsFileWhenItCannotBeMapped) {
  const std::string name    = "/hobbes-unittest-txn-unmappable." + str::from(getpid());
  // the transaction's file: "." + name + ".txn", with '/' as '_'
  const std::string txnFile = "._" + name.substr(1) + ".txn";
  unlink(txnFile.c_str());
  EXPECT_EQ(::mkfifo(txnFile.c_str(), S_IRUSR | S_IWUSR), 0);

  const size_t attempts = 20;
  const size_t before   = openDescriptorCount();
  size_t       threw    = 0;
  for (size_t i = 0; i < attempts; ++i) {
    try {
      storage::Transaction txn(name);
    } catch (std::exception&) {
      ++threw;
    }
  }
  const size_t after = openDescriptorCount();
  const size_t left  = descriptorsOn(txnFile);
  unlink(txnFile.c_str());

  EXPECT_EQ(threw, attempts);
  // none of this process's descriptors is on the pipe, and it has no more
  // open than it had (other threads may open a few, but not one per attempt)
  EXPECT_EQ(left, size_t(0));
  EXPECT_TRUE(after < before + attempts);
}

// A transaction's file is mapped 10MB at a time, and a transaction that
// outgrows its mapping gets a larger one in its place. The bytes read in
// before that must still be there afterwards, and the ones that follow must
// land after them.
TEST(Storage, TransactionKeepsWhatItReadWhenItsMappingGrows) {
  const size_t pageSize = 64 * 1024;
  const size_t valSize  = pageSize + sizeof(uint32_t);
  const size_t mapStep  = 10485760;

  const std::string name    = "/hobbes-unittest-txn-grow." + str::from(getpid());
  // the transaction's file: "." + name + ".txn", with '/' as '_'
  const std::string txnFile = "._" + name.substr(1) + ".txn";
  unlink(txnFile.c_str());

  // each byte says where in the transaction it is (251 is prime, so the
  // pattern does not line up with pages or blocks)
  auto byteAt = [](size_t i) { return static_cast<uint8_t>(i % 251); };

  {
    storage::writer      w(storage::bytes(), name, valSize, 4, storage::WaitPolicy::Spin);
    storage::reader      rd(storage::consumeQueue(name), storage::WaitPolicy::Spin);
    storage::rpipe       p(&rd);
    storage::Transaction txn(name);

    // 162 pages of 64KB: a little over the first mapping, a page at a time
    const size_t pages   = mapStep / pageSize + 2;
    size_t       written = 0;
    bool         done    = false;
    for (size_t k = 0; k < pages; ++k) {
      uint8_t* page = w.next();
      for (size_t i = 0; i < pageSize; ++i) {
        page[i] = byteAt(written + i);
      }
      written += pageSize;
      const uint8_t  state = (k + 1 == pages) ? PRIV_HSTORE_PAGE_STATE_COMMIT : PRIV_HSTORE_PAGE_STATE_CONT;
      const uint32_t end   = (static_cast<uint32_t>(state) << 24) | static_cast<uint32_t>(pageSize);
      memcpy(page + pageSize, &end, sizeof(end));
      w.push();

      for (size_t i = 0; i < pageSize; i += 1024) {
        done = txn.readToCompletion(p, 0, []{});
      }
    }
    EXPECT_TRUE(done);
    EXPECT_EQ(txn.size(), written);
    EXPECT_TRUE(txn.canRead(written));

    // the file is now longer than the first mapping was
    struct stat sb;
    EXPECT_EQ(::stat(txnFile.c_str(), &sb), 0);
    EXPECT_TRUE(static_cast<size_t>(sb.st_size) > mapStep);

    size_t         wrong = 0;
    const uint8_t* got   = txn.ptr();
    for (size_t i = 0; i < written; ++i) {
      if (got[i] != byteAt(i)) { ++wrong; }
    }
    EXPECT_EQ(wrong, size_t(0));
  }
  unlink(txnFile.c_str());
}
