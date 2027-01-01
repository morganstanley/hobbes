// Fuzz the two ends of a shared-memory queue (hobbes/storage.H) against the
// process at the other end.
//
// A producer and its reader share the queue's header, its indexes, its wait
// state and the word that ends each page, and either can store anything there
// at any time. So a value that is checked and then loaded again is not the
// value that was checked. Changing the segment between calls would not show
// that, and changing it from a second thread would not do the same thing twice.
//
// So the peer moves at each load. Clang calls __sanitizer_cov_load* in
// front of every load of code that is built with
// -fsanitize-coverage=trace-loads, and the queue is all in a header, so this
// file's copy of it is built that way. Where a load is from the segment, the
// next bytes of the input say what the peer stores there first. The code is
// the code that hog and its producers run, and an input always does the same.
//
// With a compiler that has no such option the peer moves between calls only.
//
// What this does not do is run both ends at once: whether they lose a value or
// both go to sleep is about the order of their steps (see scripts/esbmc).

#include <hobbes/storage.H>

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <exception>
#include <memory>
#include <stdexcept>
#include <string>
#include <vector>

#include <sys/mman.h>
#include <unistd.h>

#if defined(__has_feature)
#if __has_feature(address_sanitizer)
#include <sanitizer/asan_interface.h>
#endif
#endif
#if !defined(ASAN_POISON_MEMORY_REGION)
#define ASAN_POISON_MEMORY_REGION(p, n) (static_cast<void>(p), static_cast<void>(n))
#endif

#if defined(HOBBES_PEER_MOVES_AT_LOADS)
#define PEER_CODE __attribute__((no_sanitize("coverage")))
#else
#define PEER_CODE
#endif

namespace {

using namespace hobbes;

const size_t controlWords = sizeof(storage::ShQueueData) / sizeof(uint32_t);

struct Peer {
  const uint8_t* next = nullptr; // what is left of the input
  const uint8_t* end  = nullptr;
  uint8_t*  lo      = nullptr;   // the segment that is shared with the peer
  uint8_t*  hi      = nullptr;
  uint32_t* control = nullptr;   // the queue's indexes and states in it
  unsigned  settled = 0;
};
Peer peer;

PEER_CODE bool spent() { return peer.next == peer.end; }
PEER_CODE uint8_t byte() { return spent() ? 0 : *peer.next++; }
PEER_CODE uint32_t word() {
  uint32_t r = 0;
  for (int i = 0; i < 4; ++i) { r = (r << 8) | byte(); }
  return r;
}

// a number that is likely to mean something to the other end
PEER_CODE uint32_t someWord() {
  switch (byte() % 4) {
  case 0:  return byte();                                                // an index, or a state
  case 1:  { const uint32_t s = byte() % 5; return (s << 24) | byte(); } // the end of a page
  case 2:  return ~static_cast<uint32_t>(byte());
  default: return word();
  }
}

// the peer's move in front of a load of 'n' bytes at 'p'
PEER_CODE void move(uint8_t* p, size_t n) {
  if (p < peer.lo || p >= peer.hi || static_cast<size_t>(peer.hi - p) < n) {
    return;
  }
  if (spent()) {
    // let every wait end: an index, a wait state and a page's end word each
    // come to a value that is not the one being waited on
    static const uint32_t settle[] = { 0, 1, static_cast<uint32_t>(PRIV_HSTORE_PAGE_STATE_COMMIT) << 24 };
    if (n == sizeof(uint32_t)) {
      __builtin_memcpy(p, &settle[peer.settled++ % 3], sizeof(uint32_t));
    }
    return;
  }
  // (mostly it does nothing: nearly any change ends the session, and the
  // mistakes to find are some way into one)
  const uint8_t what = byte() % 16;
  if (what < 13) {
    return;
  }
  const uint32_t x = someWord();
  if (what == 13 && peer.control != nullptr) {
    // (the wait state is exchanged and not loaded, so it is changed from here)
    peer.control[byte() % controlWords] = x;
  } else if (n == sizeof(uint32_t)) {
    __builtin_memcpy(p, &x, sizeof(x));
  } else if (n == sizeof(uint64_t)) {
    const uint64_t y = (what == 14) ? ~static_cast<uint64_t>(x) : x;
    __builtin_memcpy(p, &y, sizeof(y));
  }
}

PEER_CODE void moveBetweenCalls() {
#if !defined(HOBBES_PEER_MOVES_AT_LOADS)
  for (size_t i = 0; peer.control != nullptr && i < controlWords; ++i) {
    move(reinterpret_cast<uint8_t*>(peer.control + i), sizeof(uint32_t));
  }
#endif
}

// the peer stops when this goes out of scope
struct Sharing {
  Sharing(uint8_t* lo, size_t n, uint32_t* control) { peer.lo = lo; peer.hi = lo + n; peer.control = control; }
  ~Sharing() { peer.lo = peer.hi = nullptr; peer.control = nullptr; }
};

// a wait that times out is given up, as hog gives up a session
[[noreturn]] void giveUp() { throw std::runtime_error("timed out"); }
const size_t timeoutNS = 1;

void require(bool ok, const char* what) {
  if (!ok) {
    fprintf(stderr, "fuzz-queue-peer: %s\n", what);
    abort();
  }
}

// the reader's end, over a segment that the peer made
void fuzzReader() {
  const size_t pageSize = 64;
  const uint8_t how = byte();

  storage::ShQueueHeader hdr;
  hdr.ready  = 1;
  hdr.valsz  = (how & 1) ? byte() : 4 * size_t{byte()};
  hdr.count  = byte() % 16;
  hdr.metasz = byte();

  // a segment as long as that takes, or a little shorter
  const size_t metaLen = storage::align<size_t>(sizeof(hdr) + hdr.metasz, pageSize);
  const size_t whole   = metaLen + sizeof(storage::ShQueueData) + hdr.valsz * hdr.count;
  const size_t size    = whole - ((how & 2) ? std::min<size_t>(byte(), whole) : 0);

  // (of exactly that size, so that ASan reports the first byte past it)
  void* mem = nullptr;
  if (size == 0 || posix_memalign(&mem, pageSize, size) != 0) {
    return;
  }
  std::unique_ptr<void, decltype(&free)> segment(mem, &free);
  auto* seg = static_cast<uint8_t*>(mem);
  memset(seg, 0, size);
  memcpy(seg, &hdr, std::min(size, sizeof(hdr)));
  for (size_t i = sizeof(hdr); i < std::min(size, sizeof(hdr) + hdr.metasz); ++i) {
    seg[i] = byte();
  }

  // some values are in the queue already, as pages that a producer has ended
  const bool hasControl = size >= metaLen + sizeof(storage::ShQueueData);
  if (size == whole && hdr.count > 0 && hdr.valsz >= sizeof(uint32_t)) {
    reinterpret_cast<storage::ShQueueData*>(seg + metaLen)->wi = byte() % hdr.count;
    for (size_t i = 0; i < hdr.count; ++i) {
      const uint8_t  b   = byte();
      const uint32_t end = (static_cast<uint32_t>(1 + b % 3) << 24) | static_cast<uint32_t>(b % (hdr.valsz - sizeof(uint32_t) + 1));
      memcpy(seg + whole - i * hdr.valsz - sizeof(end), &end, sizeof(end));
    }
  }

  storage::QueueConnection qc;
  qc.shfd    = -1;
  qc.data    = seg;
  qc.datasz  = size;
  qc.pagesz  = pageSize;
  qc.shmname = "fuzz";

  Sharing sharing(seg, size, hasControl ? reinterpret_cast<uint32_t*>(seg + metaLen) : nullptr);
  storage::reader rd(qc, storage::Spin);

  if (how & 4) {
    int qos = 0, cm = 0;
    storage::statements ss;
    storage::readSessionDescription(rd.meta(), &qos, &cm, &ss);
  }

  if (how & 8) {
    // the queue by itself: each value it hands out is all in the segment
    const size_t valsz = rd.config().valuesz;
    while (!spent()) {
      moveBetweenCalls();
      const uint8_t* v = (byte() & 1) ? rd.pollNext() : rd.next(timeoutNS, giveUp);
      if (v != nullptr) {
        require(v >= seg && v <= seg + size && valsz <= static_cast<size_t>(seg + size - v), "a value is outside the segment");
        rd.pop();
      }
    }
    return;
  }

  storage::rpipe p(&rd);
  while (!spent()) {
    moveBetweenCalls();
    // (a buffer of exactly the size asked for, for the same reason)
    const size_t sz = byte();
    std::unique_ptr<uint8_t[]> dst(new uint8_t[sz]);
    uint8_t state = 0;
    const size_t n = p.read(dst.get(), sz, &state, timeoutNS, giveUp);
    require(n <= sz, "more was read than was asked for");
  }
}

// A producer's queue, in shared memory as a producer makes it. A writer never
// unmaps its segment, so there is one for each shape, and each input gets a
// copy of the writer as it was made.
struct Queue {
  Queue(size_t valsz, size_t count)
    : w(storage::bytes(), name(valsz), valsz, count, storage::Spin) {
    // (nobody else opens it, and a run that crashes would leave it behind)
    shm_unlink(name(valsz).c_str());

    const auto&  cfg      = w.config();
    const size_t pageSize = static_cast<size_t>(sysconf(_SC_PAGESIZE));
    control = reinterpret_cast<uint8_t*>(const_cast<uint32_t*>(cfg.wstate));
    used    = sizeof(storage::ShQueueData) + valsz * count;

    // (the queue starts on a page of its own, after that of the header)
    ASAN_POISON_MEMORY_REGION(control - pageSize, pageSize);
    ASAN_POISON_MEMORY_REGION(control + used, storage::align(used, pageSize) - used);
  }
  static std::string name(size_t valsz) {
    return "/hobbes-fuzz-queue." + std::to_string(getpid()) + "." + std::to_string(valsz);
  }

  storage::writer w;
  uint8_t*        control;
  size_t          used;
};

const std::vector<Queue*>& queues() {
  static const std::vector<Queue*> qs = [] {
    std::vector<Queue*> r;
    try {
      r.push_back(new Queue(8, 2));
      r.push_back(new Queue(16, 3));
      r.push_back(new Queue(64, 11));
    } catch (const std::exception& e) {
      // no shared memory is a problem of the environment and not a finding
      fprintf(stderr, "fuzz-queue-peer: fatal environment error: %s\n", e.what());
      exit(1);
    }
    return r;
  }();
  return qs;
}

// the producer's end, over a queue that the peer reads
void fuzzWriter() {
  const uint8_t how = byte();
  Queue& q = *queues()[how % queues().size()];
  memset(q.control, 0, q.used);

  storage::writer w(q.w);
  const size_t valsz = w.config().valuesz;
  Sharing sharing(q.control, q.used, reinterpret_cast<uint32_t*>(q.control));
  moveBetweenCalls();

  storage::wpipe p(&w, (how & 0x80) ? storage::Unreliable : storage::Reliable, timeoutNS, giveUp);
  while (!spent()) {
    moveBetweenCalls();
    const uint8_t op = byte();
    switch (op % 4) {
    case 0:  p.commit();   break;
    case 1:  p.rollback(); break;
    default: {
      const size_t sz = byte() % (3 * valsz);
      std::unique_ptr<uint8_t[]> src(new uint8_t[sz]);
      memset(src.get(), op, sz);
      p.write(src.get(), sz);
      break;
    }
    }
  }
}

} // namespace

#if defined(HOBBES_PEER_MOVES_AT_LOADS)
extern "C" {
PEER_CODE void __sanitizer_cov_load1(uint8_t*) {}
PEER_CODE void __sanitizer_cov_load2(uint16_t*) {}
PEER_CODE void __sanitizer_cov_load4(uint32_t* p) { move(reinterpret_cast<uint8_t*>(p), sizeof(*p)); }
PEER_CODE void __sanitizer_cov_load8(uint64_t* p) { move(reinterpret_cast<uint8_t*>(p), sizeof(*p)); }
PEER_CODE void __sanitizer_cov_load16(__uint128_t*) {}
}
#endif

// Without the calls this finds next to nothing and looks the same, so see that
// they are made before the first input.
#if defined(HOBBES_PEER_MOVES_AT_LOADS)
extern "C" int LLVMFuzzerInitialize(int*, char***) {
  static volatile uint32_t shared[controlWords];
  const uint8_t moves[] = { 15, 0, 42 }; // store 42 where the load is from
  auto* p = reinterpret_cast<uint8_t*>(const_cast<uint32_t*>(shared));
  peer.next = moves;
  peer.end  = moves + sizeof(moves);
  Sharing sharing(p, sizeof(shared), nullptr);
  require(shared[0] == 42, "the peer's moves are not made at loads (-fsanitize-coverage=trace-loads)");
  return 0;
}
#endif

extern "C" int LLVMFuzzerTestOneInput(const uint8_t* data, size_t size) {
  peer = Peer();
  peer.next = data;
  peer.end  = data + size;
  try {
    if (byte() & 1) {
      fuzzWriter();
    } else {
      fuzzReader();
    }
  } catch (const std::exception&) {
    // refusing what the peer did is the expected behavior
  }
  return 0;
}
