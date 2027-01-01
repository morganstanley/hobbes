#include "test.H"

#include "../bin/hog/config.H"
#include "../bin/hog/batchrecv.H"
#include "../bin/hog/boot/gen/boot.H"
#include "../bin/hog/batchsend.H"
#include "../bin/hog/local.H"
#include "../bin/hog/hstore_bridge.H"
#include "../bin/hog/netconnection.H"
#include "../bin/hog/network.H"
#include "../bin/hog/path.H"
#include "../bin/hog/grouphost.H"
#include "../bin/hog/queuesession.H"
#include "../bin/hog/recovery.H"
#include "../bin/hog/session.H"
#include "../bin/hog/stat.H"
#include "../bin/hog/typecost.H"

#include <hobbes/eval/hlock.H>
#include <hobbes/ipc/net.H>
#include <hobbes/events/events.H>

#include <algorithm>
#include <atomic>
#include <chrono>
#include <cerrno>
#include <cstring>
#include <filesystem>
#include <fstream>
#include <functional>
#include <future>
#include <iterator>
#include <limits>
#include <map>
#include <memory>
#include <mutex>
#include <random>
#include <sstream>
#include <stdexcept>
#include <string>
#include <thread>
#include <vector>

#include <csignal>
#include <fcntl.h>
#include <pthread.h>
#include <sys/file.h>
#include <sys/mman.h>
#include <sys/resource.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/time.h>
#include <sys/wait.h>
#include <unistd.h>
#include <zlib.h>

namespace {

class TempDir {
public:
  explicit TempDir(const char* pattern) {
    std::vector<char> tmp(pattern, pattern + strlen(pattern) + 1);
    const char* result = mkdtemp(tmp.data());
    if (result == nullptr) {
      throw std::runtime_error("failed to create test directory");
    }
    this->path = result;
  }

  ~TempDir() {
    std::error_code ignored;
    std::filesystem::remove_all(this->path, ignored);
  }

  const std::string& str() const { return this->path; }

private:
  std::string path;
};

// Sessions log what they do to a hog stat file, which is one for the whole
// process and by default the one that a hog running on this machine uses. Any
// test that runs a session calls this first, to have that file elsewhere.
void useOwnStatFile() {
  static TempDir dir("/tmp/hobbes-hog-stat-XXXXXX");
  hog::StatFile::directory = dir.str();
}

class BufferConnection : public hog::NetConnection {
public:
  explicit BufferConnection(const std::string& body) : BufferConnection(frame(body)) {}

  explicit BufferConnection(std::vector<uint8_t> data) : data(std::move(data)), pos(0) {}

  static std::vector<uint8_t> frame(const std::string& body) {
    const uint64_t size = body.size();
    std::vector<uint8_t> result(sizeof(size) + body.size());
    memcpy(result.data(), &size, sizeof(size));
    memcpy(result.data() + sizeof(size), body.data(), body.size());
    return result;
  }

  bool send(const void*, size_t) override { return false; }
  bool sendFile(int) override { return false; }

  bool receive(void* dst, size_t size) override {
    if (size > this->data.size() - this->pos) {
      errno = 0;
      return false;
    }
    memcpy(dst, this->data.data() + this->pos, size);
    this->pos += size;
    return true;
  }

  std::string remoteHost() override { return "test"; }
  int remotePort() override { return 0; }

private:
  std::vector<uint8_t> data;
  size_t pos;
};

class ClosingConnection : public hog::NetConnection {
public:
  explicit ClosingConnection(std::promise<void>* closed) : closed(closed) {}
  ~ClosingConnection() override { this->closed->set_value(); }

  bool send(const void*, size_t) override { return false; }
  bool sendFile(int) override { return false; }
  bool receive(void*, size_t) override { errno = 0; return false; }
  std::string remoteHost() override { return "test"; }
  int remotePort() override { return 0; }

private:
  std::promise<void>* closed;
};

template <typename T>
void appendValue(std::vector<uint8_t>* bytes, const T& value) {
  const auto* p = reinterpret_cast<const uint8_t*>(&value);
  bytes->insert(bytes->end(), p, p + sizeof(value));
}

template <typename C>
void appendSized(std::vector<uint8_t>* bytes, const C& value) {
  appendValue(bytes, value.size());
  bytes->insert(bytes->end(), value.begin(), value.end());
}

void appendFrame(std::vector<uint8_t>* bytes, const std::vector<uint8_t>& body) {
  const uint64_t size = body.size();
  appendValue(bytes, size);
  bytes->insert(bytes->end(), body.begin(), body.end());
}

std::vector<uint8_t> zlibCompress(const std::vector<uint8_t>& input) {
  uLongf size = compressBound(input.size());
  std::vector<uint8_t> result(size);
  const int rc = compress2(result.data(), &size, input.data(), input.size(), Z_BEST_SPEED);
  if (rc != Z_OK) {
    throw std::runtime_error("test compression failed");
  }
  result.resize(size);
  return result;
}

bool processMapsContain(const std::string& path) {
#if defined(__linux__)
  std::ifstream maps("/proc/self/maps");
  std::string line;
  while (std::getline(maps, line)) {
    if (line.find(path) != std::string::npos) {
      return true;
    }
  }
#else
  (void)path;
#endif
  return false;
}

// A producer's end of a queue, as a storage group makes it, but with a say in
// what the queue claims to hold
class TestProducer {
public:
  TestProducer(const std::string& group, const hobbes::ty::desc& type, uint32_t version = HSTORE_VERSION) : group(group) {
    static std::atomic<uint64_t> ids{0};
    this->id = hobbes::storage::ProcThread(static_cast<uint64_t>(getpid()), ++ids);
    this->shmname = hobbes::storage::sharedMemName(group, this->id);

    hobbes::storage::bytes meta;
    hobbes::ty::w(version, &meta);
    hobbes::ty::w(static_cast<int>(hobbes::storage::Reliable), &meta);
    hobbes::ty::w(static_cast<int>(hobbes::storage::AutoCommit), &meta);
    hobbes::ty::w(uint32_t{1}, &meta);
    hobbes::ty::ws(std::string("x"), &meta);
    hobbes::ty::w(uint64_t{0}, &meta);
    hobbes::ty::ws(std::string(), &meta);
    hobbes::ty::ws(std::string(), &meta);
    hobbes::ty::w(uint32_t{0}, &meta);
    hobbes::ty::w(uint32_t{0}, &meta);
    hobbes::ty::ws(hobbes::ty::encoding(type), &meta);

    this->writer = std::make_unique<hobbes::storage::writer>(meta, this->shmname, size_t{256}, size_t{queueSize}, hobbes::storage::Platform);
  }

  ~TestProducer() {
    // (where a reader keeps the transaction that it is reading)
    std::string txn = this->shmname;
    std::replace(txn.begin(), txn.end(), '/', '_');
    ::unlink(("." + txn + ".txn").c_str());
  }

  // log 'n' values and return true, or false if the queue stayed full (a
  // reliable producer would wait for as long as it did)
  bool log(int n) {
    for (int i = 0; i < n; ++i) {
      std::vector<uint8_t> txn;
      appendValue(&txn, uint32_t{0});
      appendValue(&txn, i);
      if (!page(txn, static_cast<uint32_t>(txn.size()))) {
        return false;
      }
    }
    return true;
  }

  // log a page of a value, which continues in the next page or is the last of its transaction
  bool logPart(int x, bool last) {
    std::vector<uint8_t> part;
    appendValue(&part, uint32_t{0});
    appendValue(&part, x);
    return page(part, static_cast<uint32_t>(part.size()), last ? PRIV_HSTORE_PAGE_STATE_COMMIT : PRIV_HSTORE_PAGE_STATE_CONT);
  }

  // log 'n' pages that don't compress
  bool logNoise(int n) {
    std::mt19937 rnd(n);
    for (int i = 0; i < n; ++i) {
      std::vector<uint8_t> txn;
      while (txn.size() < 240) {
        appendValue(&txn, static_cast<uint32_t>(rnd()));
      }
      if (!page(txn, static_cast<uint32_t>(txn.size()))) {
        return false;
      }
    }
    return true;
  }

  // log a page that says it holds more than a page can
  bool logCorruptPage() {
    return page(std::vector<uint8_t>(), 0xFFFFFF);
  }

  // publish a page of a value without saying how the page ends, which an
  // unreliable producer does for a moment with each page
  bool logUndecided(int x) {
    std::vector<uint8_t> part;
    appendValue(&part, uint32_t{0});
    appendValue(&part, x);
    return page(part, static_cast<uint32_t>(part.size()), PRIV_HSTORE_PAGE_STATE_TENTATIVE);
  }

  // say how the page that was published last ends
  void decideLastPage(uint8_t state) {
    uint32_t end = 0;
    memcpy(&end, this->lastEnd, sizeof(end));
    end = (static_cast<uint32_t>(state) << 24) | (end & 0xFFFFFF);
    memcpy(this->lastEnd, &end, sizeof(end));
  }

  hobbes::storage::QueueConnection connect() const { return hobbes::storage::consumeQueue(this->shmname); }

  static const size_t queueSize = 10;

  std::string                 group;
  hobbes::storage::ProcThread id;
  std::string                 shmname;
private:
  std::unique_ptr<hobbes::storage::writer> writer;
  uint8_t* lastEnd = nullptr; // the end word of the page that was published last

  bool page(const std::vector<uint8_t>& data, uint32_t size, uint8_t state = PRIV_HSTORE_PAGE_STATE_COMMIT) {
    // (longer than it takes to set up a session, even in a slow sanitizer build)
    const auto deadline = std::chrono::steady_clock::now() + std::chrono::minutes(3);
    uint8_t* p = nullptr;
    while ((p = this->writer->pollNext()) == nullptr) {
      if (std::chrono::steady_clock::now() > deadline) {
        return false;
      }
      std::this_thread::sleep_for(std::chrono::milliseconds(1));
    }
    const uint32_t end = (static_cast<uint32_t>(state) << 24) | size;
    std::copy(data.begin(), data.end(), p);
    this->lastEnd = p + this->writer->config().valuesz - sizeof(end);
    memcpy(this->lastEnd, &end, sizeof(end));
    this->writer->push();
    return true;
  }
};

// a reader thread as hog starts one for each queue that is registered
class TestReader {
public:
  TestReader(const TestProducer& p, const std::function<void(const hobbes::storage::QueueConnection&, std::atomic<bool>&)>& session) : connected(true) {
    useOwnStatFile();
    const auto qc = p.connect();
    this->thread = std::thread([this, qc, session, group = p.group]() {
      hog::runQueueSession(group, qc, hobbes::storage::Platform, this->connected, [&](const hobbes::storage::QueueConnection& sqc) {
        session(sqc, this->connected);
      });
    });
  }
  ~TestReader() { disconnect(); }

  void disconnect() {
    this->connected = false;
    if (this->thread.joinable()) {
      this->thread.join();
    }
  }
private:
  std::atomic<bool> connected;
  std::thread       thread;
};

// a type that hog refuses (a producer could have its values loaded as anything)
hobbes::ty::desc refusedType() {
  return hobbes::ty::fileRef(hobbes::ty::prim("int"));
}

// what was stored, in order, in the log files in 'dir' (of which there must be 'count')
std::vector<int> storedValues(const std::string& dir, size_t count = 1) {
  std::vector<std::string> logs;
  for (const auto& e : std::filesystem::directory_iterator(dir)) {
    if (e.path().extension() == ".log") { logs.push_back(e.path().string()); }
  }
  if (logs.size() != count) {
    throw std::runtime_error("expected " + std::to_string(count) + " log file(s) in " + dir + " but there are " + std::to_string(logs.size()));
  }

  std::vector<int> result;
  for (const auto& log : logs) {
    hobbes::fregion::reader r(log);
    auto& xs = r.series<int>("x");
    int x = 0;
    while (xs.next(&x)) {
      result.push_back(x);
    }
  }
  std::sort(result.begin(), result.end()); // (batches are read latest first)
  return result;
}

std::vector<int> valuesUpTo(int n) {
  std::vector<int> result;
  for (int i = 0; i < n; ++i) {
    result.push_back(i);
  }
  return result;
}

// the values in the transactions of a batchsend segment file, which must be complete
std::vector<int> segmentValues(gzFile f) {
  std::vector<int> result;
  size_t n = 0;
  int rc = 0;
  while ((rc = gzread(f, &n, sizeof(n))) == static_cast<int>(sizeof(n))) {
    uint32_t id = 0;
    int x = 0;
    if (n != sizeof(id) + sizeof(x) || gzread(f, &id, sizeof(id)) != static_cast<int>(sizeof(id)) || gzread(f, &x, sizeof(x)) != static_cast<int>(sizeof(x))) {
      throw std::runtime_error("bad transaction in segment file");
    }
    result.push_back(x);
  }
  int err = Z_OK;
  gzerror(f, &err);
  if (rc != 0 || err != Z_OK) {
    throw std::runtime_error("segment file isn't complete");
  }
  return result;
}

// the values in a segment file, where that was left
std::vector<int> segmentFileValues(const std::string& path) {
  gzFile f = gzopen(path.c_str(), "rb");
  if (f == nullptr) {
    throw std::runtime_error("no segment file " + path);
  }
  try {
    auto result = segmentValues(f);
    gzclose(f);
    return result;
  } catch (...) {
    gzclose(f);
    throw;
  }
}

void writeSegmentValue(gzFile f, int x) {
  std::vector<uint8_t> txn;
  appendValue(&txn, sizeof(uint32_t) + sizeof(x));
  appendValue(&txn, uint32_t{0});
  appendValue(&txn, x);
  if (gzwrite(f, txn.data(), static_cast<unsigned int>(txn.size())) != static_cast<int>(txn.size())) {
    throw std::runtime_error("can't write test segment");
  }
}

// make a segment file of the values [from,to), as it is after hog was killed
// while it was writing it if 'cut' says so
void makeSegment(const std::string& path, int from, int to, bool cut = false) {
  gzFile f = gzopen(path.c_str(), "wb");
  if (f == nullptr) {
    throw std::runtime_error("can't make " + path);
  }
  for (int x = from; x < to; ++x) {
    writeSegmentValue(f, x);
  }
  size_t size = 0;
  if (cut) {
    const size_t partial = 100;
    gzwrite(f, &partial, sizeof(partial));
    gzflush(f, Z_FULL_FLUSH);
    size = std::filesystem::file_size(path);
  }
  gzclose(f);
  if (cut) {
    std::filesystem::resize_file(path, size);
  }
}

std::string contents(const std::string& path) {
  std::ifstream f(path, std::ios::binary);
  return std::string(std::istreambuf_iterator<char>(f), std::istreambuf_iterator<char>());
}

// the remote end of a batchsend session, which acknowledges every file
struct TestDestination {
  std::mutex       m;
  std::vector<int> received; // the values in the segments, in the order they came
  std::map<std::string, std::vector<int>> receivedBy; // the same, by destination
  std::atomic<int> badFiles{0};
  std::atomic<int> files{0};
  std::atomic<int> open{0};
  std::atomic<int> opened{0};

  class Connection : public hog::NetConnection {
  public:
    Connection(TestDestination* d, const std::string& hostport) : d(d), hostport(hostport) { ++d->open; ++d->opened; }
    ~Connection() override { --this->d->open; }
    bool send(const void*, size_t) override { return true; }
    bool sendFile(int fd) override {
      // (the first file on a connection is the init message)
      if (this->inited) {
        gzFile f = gzdopen(::dup(fd), "rb");
        try {
          const auto xs = segmentValues(f);
          std::lock_guard<std::mutex> lk(this->d->m);
          this->d->received.insert(this->d->received.end(), xs.begin(), xs.end());
          auto& by = this->d->receivedBy[this->hostport];
          by.insert(by.end(), xs.begin(), xs.end());
        } catch (const std::exception&) {
          ++this->d->badFiles;
        }
        gzclose(f);
      }
      this->inited = true;
      ++this->d->files;
      return true;
    }
    bool receive(void* dst, size_t size) override { memset(dst, 1, size); return true; }
    std::string remoteHost() override { return "test"; }
    int remotePort() override { return 0; }
  private:
    TestDestination* d;
    std::string      hostport;
    bool             inited = false;
  };

  TestDestination() {
    hog::setNetConnectionFactory([this](const std::string& hostport) { return std::make_unique<Connection>(this, hostport); });
  }
  ~TestDestination() { hog::setNetConnectionFactory(hog::NetConnectionFactory()); }

  // wait for the sender to connect, and then to be done
  bool finished() const {
    const auto deadline = std::chrono::steady_clock::now() + std::chrono::minutes(1);
    while (this->opened == 0 || this->open != 0) {
      if (std::chrono::steady_clock::now() > deadline) {
        return false;
      }
      std::this_thread::sleep_for(std::chrono::milliseconds(10));
    }
    return true;
  }
};

// while one of these is alive, this process can't make a file larger than 'size'
class FileSizeLimit {
public:
  explicit FileSizeLimit(size_t size) {
    this->oldSig = signal(SIGXFSZ, SIG_IGN);
    getrlimit(RLIMIT_FSIZE, &this->oldLimit);
    struct rlimit l = this->oldLimit;
    l.rlim_cur = size;
    setrlimit(RLIMIT_FSIZE, &l);
  }
  ~FileSizeLimit() {
    setrlimit(RLIMIT_FSIZE, &this->oldLimit);
    signal(SIGXFSZ, this->oldSig);
  }
private:
  struct rlimit oldLimit;
  void (*oldSig)(int);
};

hog::RunMode batchSendMode() {
  hog::RunMode m;
  m.t             = hog::RunMode::batchsend;
  m.consolidate   = false;
  m.skipRecovery  = true;
  m.storageMode   = hobbes::StoredSeries::Raw;
  m.clevel        = 1;
  m.batchsendsize = 0;
  m.batchsendtime = 1000000; // a second
  m.sendto        = {"test:1"};
  m.maxSegmentBytes = 0;
  return m;
}

}

TEST(Hog, ReceiveLimitDefaultsToOneGiB) {
  const char* argv[] = {"hog", "-s", "1234"};
  const auto mode = hog::config(3, argv);
  EXPECT_EQ(mode.maxSegmentBytes, 1ull * 1024 * 1024 * 1024);
}

TEST(Hog, ReceiveLimitCanBeSetAtRuntime) {
  const char* argv[] = {"hog", "-s", "1234", "--max-segment-size", "2GB"};
  const auto mode = hog::config(5, argv);
  EXPECT_EQ(mode.maxSegmentBytes, 2ull * 1024 * 1024 * 1024);
}

TEST(Hog, ReceiveLimitMustBePositive) {
  const char* argv[] = {"hog", "-s", "1234", "--max-segment-size", "0"};
  EXPECT_EXCEPTION_MSG(hog::config(5, argv), std::runtime_error, "must be greater than zero");
}

TEST(Hog, ReceiveLimitIsOnlyValidForReceiver) {
  const char* argv[] = {"hog", "--max-segment-size", "2GB"};
  EXPECT_EXCEPTION_MSG(hog::config(3, argv), std::runtime_error, "only valid in receive mode");
}

TEST(Hog, FrameAtRuntimeLimitIsAccepted) {
  BufferConnection connection("abc");
  std::vector<uint8_t> result;
  hog::receiveIntoBuffer(connection, &result, 3);
  EXPECT_EQ(std::string(result.begin(), result.end()), std::string("abc"));
}

TEST(Hog, FramePastRuntimeLimitIsRejected) {
  BufferConnection connection("abc");
  std::vector<uint8_t> result;
  EXPECT_EXCEPTION_MSG(
    hog::receiveIntoBuffer(connection, &result, 2),
    std::runtime_error,
    "3 byte frame (max 2)"
  );
}

TEST(Hog, FrameLengthDoesNotReserveMemory) {
  // a claim of the largest frame allowed, with little or nothing behind it
  for (size_t sent : {size_t(0), size_t(100 * 1024)}) {
    std::vector<uint8_t> input;
    appendValue(&input, hog::defaultMaxSegmentBytes);
    input.resize(input.size() + sent);

    BufferConnection connection(std::move(input));
    std::vector<uint8_t> result;
    EXPECT_EXCEPTION_MSG(hog::receiveIntoBuffer(connection, &result), std::runtime_error, "failed to receive frame body");
    EXPECT_TRUE(result.capacity() <= 1024 * 1024);
  }
}

TEST(Hog, FramesOfManyPiecesAreReceivedWhole) {
  const size_t piece = 64 * 1024;
  std::vector<uint8_t> reused;
  // (the last is smaller than the one before it, whose buffer it reuses)
  for (size_t n : {size_t(0), piece - 1, piece, piece + 1, 3 * piece + 17, size_t(5)}) {
    std::string body(n, '\0');
    for (size_t i = 0; i < n; ++i) {
      body[i] = static_cast<char>(i % 251);
    }

    BufferConnection intoBuffer(body);
    hog::receiveIntoBuffer(intoBuffer, &reused);
    EXPECT_TRUE(std::string(reused.begin(), reused.end()) == body);

    BufferConnection asString(body);
    EXPECT_TRUE(hog::receiveString(asString) == body);
  }
}

TEST(Hog, GroupNameHasItsOwnLimit) {
  // the most that is asked for in one read
  class LargestRead : public BufferConnection {
  public:
    LargestRead(std::vector<uint8_t> data, size_t* largest) : BufferConnection(std::move(data)), largest(largest) {}
    bool receive(void* dst, size_t size) override {
      *this->largest = std::max(*this->largest, size);
      return BufferConnection::receive(dst, size);
    }
  private:
    size_t* largest;
  };

  const auto largestRead = [](uint64_t nameSize) {
    std::vector<uint8_t> input;
    appendFrame(&input, std::vector<uint8_t>(nameSize, 'g'));

    size_t largest = 0;
    useOwnStatFile();
    auto* sessions = hog::makeSessionGroup(false);
    hog::runRecvConnection(sessions, std::make_unique<LargestRead>(std::move(input), &largest), "./$GROUP/", hog::defaultMaxSegmentBytes);
    hog::destroySessionGroup(sessions);
    return largest;
  };

  EXPECT_EQ(largestRead(hog::maxGroupNameBytes), size_t(hog::maxGroupNameBytes));
  EXPECT_EQ(largestRead(hog::maxGroupNameBytes + 1), sizeof(uint64_t)); // only the length is read
}

TEST(Hog, InflatedDataUsesRuntimeLimit) {
  hog::InflatedByteCounter counter(3);
  counter.add(2);
  counter.add(1);
  EXPECT_EXCEPTION_MSG(counter.add(1), std::runtime_error, "inflated past 3 bytes");
}

TEST(Hog, OversizedFirstSegmentDoesNotCreateStorage) {
  TempDir tmpDir("/tmp/hobbes-hog-limit-XXXXXX");

  std::vector<uint8_t> input;
  appendFrame(&input, std::vector<uint8_t>{'g'});

  std::vector<uint8_t> init;
  appendValue(&init, uint32_t{0});
  appendValue(&init, uint32_t{0});
  appendValue(&init, size_t{0});
  appendFrame(&input, zlibCompress(init));

  // Only the length is needed: receiveIntoBuffer rejects it before reading
  // a body or allocating a storage session.
  appendValue(&input, uint64_t{65});

  useOwnStatFile();
  auto* sessions = hog::makeSessionGroup(false);
  hog::runRecvConnection(
    sessions,
    std::make_unique<BufferConnection>(std::move(input)),
    tmpDir.str() + "/$GROUP/",
    64
  );
  hog::destroySessionGroup(sessions);

  EXPECT_TRUE(std::filesystem::is_empty(tmpDir.str()));
}

TEST(Hog, CompletedConnectionWorkerReleasesConnection) {
  useOwnStatFile();
  auto* sessions = hog::makeSessionGroup(false);
  std::promise<void> closed;
  auto closedFuture = closed.get_future();

  hog::startRecvConnection(sessions, std::make_unique<ClosingConnection>(&closed), ".", 64);
  EXPECT_TRUE(closedFuture.wait_for(std::chrono::seconds(2)) == std::future_status::ready);

  hog::destroySessionGroup(sessions);
}

TEST(Hog, ClosedConnectionUnmapsItsStorageSession) {
  TempDir tmpDir("/tmp/hobbes-hog-session-XXXXXX");

  std::vector<uint8_t> input;
  appendFrame(&input, std::vector<uint8_t>{'g'});

  std::vector<uint8_t> init;
  appendValue(&init, static_cast<uint32_t>(hobbes::storage::Reliable));
  appendValue(&init, static_cast<uint32_t>(hobbes::storage::AutoCommit));
  appendValue(&init, size_t{1});

  hobbes::ty::bytes type;
  hobbes::encode(hobbes::primty("int"), &type);
  appendSized(&init, std::string("x"));
  appendValue(&init, uint64_t{0});
  appendSized(&init, std::string());
  appendSized(&init, std::string());
  appendValue(&init, uint32_t{0});
  appendValue(&init, uint32_t{0});
  appendSized(&init, type);
  appendFrame(&input, zlibCompress(init));

  // A zero-byte transaction is still a transaction, so this creates the
  // storage session without requiring a statement payload.
  std::vector<uint8_t> data;
  appendValue(&data, uint64_t{0});
  appendFrame(&input, zlibCompress(data));

  useOwnStatFile();
  auto* sessions = hog::makeSessionGroup(false);
  hog::runRecvConnection(
    sessions,
    std::make_unique<BufferConnection>(std::move(input)),
    tmpDir.str() + "/$GROUP/",
    1024
  );
  hog::destroySessionGroup(sessions);

  EXPECT_TRUE(!std::filesystem::is_empty(tmpDir.str()));
  EXPECT_TRUE(!processMapsContain(tmpDir.str()));
}

TEST(Hog, AppendingLeavesAFileThatAnotherWriterHasAsItIs) {
  // To append to an existing log file, a consolidating group opens a writer
  // on each log file in its directory, and opening a writer on an empty file
  // initializes it. A file that another writer has (a hog, or a script's
  // writeFile, that has just made it and not yet written to it) has to be
  // found to be taken before that, not after.
  TempDir tmpDir("/tmp/hobbes-hog-held-XXXXXX");
  const std::string held = tmpDir.str() + "/-7.log"; // (a name that hog gives a file here)

  struct Fd {
    int fd;
    ~Fd() { if (fd >= 0) { ::close(fd); } }
  } holder{::open(held.c_str(), O_RDWR | O_CREAT, 0600)};
  EXPECT_TRUE(holder.fd >= 0);
  EXPECT_EQ(::flock(holder.fd, LOCK_EX | LOCK_NB), 0);

  std::unique_ptr<hog::SessionGroup, void (*)(hog::SessionGroup*)> sessions(hog::makeSessionGroup(true), &hog::destroySessionGroup);
  hobbes::storage::statement stmt;
  stmt.name  = "x";
  stmt.flags = 0;
  stmt.line  = 0;
  stmt.id    = 0;
  hobbes::encode(hobbes::primty("int"), &stmt.type);
  hog::appendStorageSession(sessions.get(), tmpDir.str() + "/", hobbes::storage::Reliable, hobbes::storage::AutoCommit, hobbes::storage::statements{stmt});
  sessions.reset();

  EXPECT_EQ(std::filesystem::file_size(held), uintmax_t{0});

  // (the session went to a file of its own)
  size_t logs = 0;
  for (const auto& e : std::filesystem::directory_iterator(tmpDir.str())) {
    if (e.path().extension() == ".log") { ++logs; }
  }
  EXPECT_EQ(logs, size_t{2});
}

TEST(Hog, RefusedLocalSessionEndsAlone) {
  // Each queue is read on a thread of its own, and an error that left one
  // terminated hog. One producer's session being refused must leave the other
  // sessions as they are, must not stop the producer (which waits for room in
  // a queue that nobody reads), and must not be held against one that
  // connects later.
  for (const bool consolidate : {false, true}) {
    TempDir tmpDir("/tmp/hobbes-hog-refused-XXXXXX");
    const std::string goodDir = tmpDir.str() + "/good/", badDir = tmpDir.str() + "/bad/";
    EXPECT_TRUE(std::filesystem::create_directory(goodDir));
    EXPECT_TRUE(std::filesystem::create_directory(badDir));

    std::unique_ptr<hog::SessionGroup, void (*)(hog::SessionGroup*)> goodGroup(hog::makeSessionGroup(consolidate), &hog::destroySessionGroup);
    std::unique_ptr<hog::SessionGroup, void (*)(hog::SessionGroup*)> badGroup(hog::makeSessionGroup(consolidate), &hog::destroySessionGroup);
    auto record = [](hog::SessionGroup* sg, const std::string& dir) {
      return [sg, dir](const hobbes::storage::QueueConnection& qc, std::atomic<bool>& conn) {
        hog::recordLocalData(sg, qc, dir, hobbes::storage::Platform, conn);
      };
    };

    TestProducer good("hogtgood", hobbes::ty::prim("int"));
    TestReader   goodReader(good, record(goodGroup.get(), goodDir));
    EXPECT_TRUE(good.log(50));

    {
      TestProducer bad("hogtbad", refusedType());
      TestReader   badReader(bad, record(badGroup.get(), badDir));
      EXPECT_TRUE(bad.log(20 * TestProducer::queueSize));
      badReader.disconnect();
      EXPECT_TRUE(std::filesystem::is_empty(badDir));
    }

    TestProducer again("hogtbad", hobbes::ty::prim("int"));
    TestReader   againReader(again, record(badGroup.get(), badDir));
    EXPECT_TRUE(again.log(100));
    againReader.disconnect();

    EXPECT_TRUE(good.log(50));
    goodReader.disconnect();

    goodGroup.reset();
    badGroup.reset();
    EXPECT_TRUE(storedValues(badDir) == valuesUpTo(100));
    EXPECT_EQ(storedValues(goodDir).size(), size_t{100});
  }
}

TEST(Hog, LocalSessionThatFailsLaterKeepsWhatItStored) {
  TempDir tmpDir("/tmp/hobbes-hog-corrupt-XXXXXX");
  std::unique_ptr<hog::SessionGroup, void (*)(hog::SessionGroup*)> sessions(hog::makeSessionGroup(false), &hog::destroySessionGroup);

  TestProducer p("hogtlate", hobbes::ty::prim("int"));
  TestReader   r(p, [&](const hobbes::storage::QueueConnection& qc, std::atomic<bool>& conn) {
    hog::recordLocalData(sessions.get(), qc, tmpDir.str() + "/", hobbes::storage::Platform, conn);
  });
  EXPECT_TRUE(p.log(30));
  EXPECT_TRUE(p.logCorruptPage());
  EXPECT_TRUE(p.log(20 * TestProducer::queueSize));
  r.disconnect();

  EXPECT_TRUE(storedValues(tmpDir.str()) == valuesUpTo(30));
}

TEST(Hog, UndecidedPageEndsItsSessionWhenItsProducerDisconnects) {
  // A page that is published and never given a state can't be read, and the
  // session that waits for it used to wait for good: nothing stopped it when
  // its producer disconnected, so nothing could join its thread.
  TempDir tmpDir("/tmp/hobbes-hog-undecided-XXXXXX");
  std::unique_ptr<hog::SessionGroup, void (*)(hog::SessionGroup*)> sessions(hog::makeSessionGroup(false), &hog::destroySessionGroup);

  TestProducer p("hogtundecided", hobbes::ty::prim("int"));
  TestReader   r(p, [&](const hobbes::storage::QueueConnection& qc, std::atomic<bool>& conn) {
    hog::recordLocalData(sessions.get(), qc, tmpDir.str() + "/", hobbes::storage::Platform, conn);
  });
  EXPECT_TRUE(p.log(30));
  EXPECT_TRUE(p.logUndecided(30));

  auto disconnected = std::async(std::launch::async, [&]() { r.disconnect(); });
  const bool ended = disconnected.wait_for(std::chrono::seconds(60)) == std::future_status::ready;
  if (!ended) {
    // (let the reader go, so that the test can end)
    p.decideLastPage(PRIV_HSTORE_PAGE_STATE_COMMIT);
  }
  disconnected.wait();
  EXPECT_TRUE(ended);

  sessions.reset();
  EXPECT_TRUE(storedValues(tmpDir.str()) == valuesUpTo(30));
}

TEST(Hog, QueueSegmentHasOneReader) {
  // a queue has one read index and its reader has one file to keep its
  // transaction in, so a segment that is being read can't be claimed again
  TestProducer p("hogtclaim", hobbes::ty::prim("int"));
  TestProducer q("hogtclaim", hobbes::ty::prim("int"));
  // (a claim is made with the descriptor of a connection, which readers aren't given)
  auto withDescriptor = [](const TestProducer& of, const std::function<void(const hobbes::storage::QueueConnection&)>& f) {
    auto qc = of.connect();
    const hog::HeldQueue held(qc);
    f(qc);
  };

  withDescriptor(p, [&](const hobbes::storage::QueueConnection& pc) {
    withDescriptor(p, [&](const hobbes::storage::QueueConnection& pc2) {
      withDescriptor(q, [&](const hobbes::storage::QueueConnection& qc) {
        {
          hog::QueueClaim a(pc);
          EXPECT_TRUE(a.held());

          // the same segment, through another mapping of it
          hog::QueueClaim b(pc2);
          EXPECT_FALSE(b.held());

          // another producer's
          hog::QueueClaim c(qc);
          EXPECT_TRUE(c.held());

          // a claim that isn't held has nothing to give up
          b.release();
          hog::QueueClaim d(pc2);
          EXPECT_FALSE(d.held());

          // until the reader that has the segment ends
          a.release();
          EXPECT_FALSE(a.held());
          hog::QueueClaim e(pc2);
          EXPECT_TRUE(e.held());
        }

        // (a claim is given up with the object, too)
        hog::QueueClaim again(pc);
        EXPECT_TRUE(again.held());
      });
    });
  });
}

TEST(Hog, SessionLetsGoOfItsQueueSegment) {
  // Nothing else unmaps a segment, and one that stays mapped keeps its pages
  // in the collector after its producer has exited and unlinked it.
  TestProducer p("hogtheld", hobbes::ty::prim("int"));
  auto qc = p.connect();

  std::atomic<bool> conn{false};
  bool ran = false;
  hog::runQueueSession(p.group, qc, hobbes::storage::Platform, conn, [&](const hobbes::storage::QueueConnection& sqc) {
    ran = true;
    EXPECT_EQ(sqc.shfd, -1);
    EXPECT_EQ(::msync(sqc.data, sqc.pagesz, MS_ASYNC), 0);
  });
  EXPECT_TRUE(ran);

  // (as long as nothing else in the process has been given the number or the address since)
  EXPECT_EQ(::fcntl(qc.shfd, F_GETFD), -1);
  EXPECT_EQ(::msync(qc.data, qc.pagesz, MS_ASYNC), -1);
}

namespace {

// a group's socket as hog serves it, on the event loop of this thread
class TestGroupHost {
public:
  explicit TestGroupHost(const std::string& group, const hog::AcceptF& acceptF = hog::AcceptF()) : group(group), base("/tmp/hobbes-hog-host-XXXXXX"), out("/tmp/hobbes-hog-hostout-XXXXXX"), sessions(hog::makeSessionGroup(false), &hog::destroySessionGroup) {
    useOwnStatFile();

    this->mode.t              = hog::RunMode::local;
    this->mode.dir            = this->out.str() + "/";
    this->mode.groupServerDir = this->base.str();
    this->mode.consolidate    = false;
    this->mode.skipRecovery   = true;
    this->mode.storageMode    = hobbes::StoredSeries::Raw;

    hog::watchRetiredReaders(this->retired);
    this->host = hog::hostGroup(this->sessions.get(), 0, group, this->mode, this->connections, this->retired, acceptF);
  }

  ~TestGroupHost() {
    hog::closeGroupHost(this->host);
    while (!this->connections.empty()) {
      hog::teardownGroupHostConn(this->connections.begin()->first, this->connections, this->retired);
    }

    // (the readers use what is destroyed after this)
    if (!until([this]() { return this->retired.readers.empty(); })) {
      std::cerr << "a queue reader of group '" << this->group << "' has not ended, and can't be left running" << std::endl;
      std::abort();
    }
    hobbes::unregisterEventHandler(this->retired.wake[0]);
    ::close(this->retired.wake[0]);
    ::close(this->retired.wake[1]);
  }

  // run the event loop until 'done' says so, and say whether it did before long
  bool until(const std::function<bool()>& done) {
    // (longer than it takes to set up a session, even in a slow sanitizer build)
    const auto deadline = std::chrono::steady_clock::now() + std::chrono::minutes(3);
    while (!done()) {
      if (std::chrono::steady_clock::now() > deadline) {
        return false;
      }
      hobbes::stepEventLoop(10);
    }
    return true;
  }

  // how many readers the connections that are open have
  size_t readers() const {
    size_t n = 0;
    for (const auto& c : this->connections) {
      n += c.second.readers.size();
    }
    return n;
  }

  // how many of them read the queue of a producer
  size_t readersOf(const TestProducer& p) const {
    size_t n = 0;
    for (const auto& c : this->connections) {
      for (const auto& r : c.second.readers) {
        if (r.queue == p.shmname) { ++n; }
      }
    }
    return n;
  }

  std::string           group;
  TempDir               base, out;
  hog::RunMode          mode;
  hog::GroupConnections connections;
  hog::RetiredReaders   retired;
private:
  std::unique_ptr<hog::SessionGroup, void (*)(hog::SessionGroup*)> sessions;
  int host = -1;
};

// a producer's connection to a group's socket
class TestRegistrar {
public:
  // (connecting sends the version that the host expects first)
  explicit TestRegistrar(const TestGroupHost& h) : fd(hobbes::storage::connectGroupHost(h.group, h.base.str())) { }
  ~TestRegistrar() { disconnect(); }

  // what registerSHMAlloc sends for a queue
  void registerQueue(const TestProducer& p) {
    uint8_t msg[1 + sizeof(hobbes::storage::ProcThread)] = {0};
    msg[0] = static_cast<uint8_t>(static_cast<uint8_t>(hobbes::storage::Platform) << 1);
    memcpy(msg + 1, &p.id, sizeof(p.id));
    sendAll(msg, sizeof(msg));
  }

  void disconnect() {
    if (this->fd >= 0) {
      ::close(this->fd);
      this->fd = -1;
    }
  }
private:
  int fd;

  void sendAll(const void* d, size_t n) {
    if (::send(this->fd, d, n, 0) != static_cast<ssize_t>(n)) {
      throw std::runtime_error("failed to send to a group host");
    }
  }
};

}

TEST(Hog, QueueRegisteredTwiceGetsOneReader) {
  // A reader used to be started for every registration, and two readers of a
  // queue take pages from each other and write over each other's transaction.
  TestProducer p("hogttwice", hobbes::ty::prim("int"));
  TestProducer q("hogttwice", hobbes::ty::prim("int"));
  TestProducer r("hogttwice", hobbes::ty::prim("int"));
  TestGroupHost h("hogttwice");

  TestRegistrar c(h);
  c.registerQueue(p);
  EXPECT_TRUE(h.until([&]() { return h.readers() == 1; }));

  // again on the same connection and on another one, each followed by a queue
  // that has no reader, whose reader says that the one before has been handled
  TestRegistrar d(h);
  c.registerQueue(p);
  c.registerQueue(q);
  d.registerQueue(p);
  d.registerQueue(r);
  EXPECT_TRUE(h.until([&]() { return h.readersOf(q) == 1 && h.readersOf(r) == 1; }));
  EXPECT_EQ(h.readersOf(p), size_t{1});
  EXPECT_EQ(h.readers(), size_t{3});
  EXPECT_EQ(h.connections.size(), size_t{2});

  // the one reader of the queue goes on reading it
  EXPECT_TRUE(p.log(20 * TestProducer::queueSize));

  // once its connection has closed and its reader has ended, the queue can be registered
  c.disconnect();
  EXPECT_TRUE(h.until([&]() { return h.connections.size() == 1 && h.retired.readers.empty(); }));
  d.registerQueue(p);
  EXPECT_TRUE(h.until([&]() { return h.readers() == 2; }));
  EXPECT_TRUE(p.log(20 * TestProducer::queueSize));
}

TEST(Hog, ClosedConnectionDoesNotHoldUpItsGroupHost) {
  // The readers of a connection were joined on the event loop when it closed.
  // A reader ends when it finds its queue empty, so one whose producer went on
  // logging kept every group waiting.
  TestProducer p("hogtbusy", hobbes::ty::prim("int"));
  TestProducer q("hogtbusy", hobbes::ty::prim("int"));
  TestGroupHost h("hogtbusy");

  TestRegistrar c(h);
  c.registerQueue(p);
  EXPECT_TRUE(h.until([&]() { return h.readers() == 1; }));

  // (stopped when this scope is left, however it is left: a check that fails throws)
  struct Busy {
    std::atomic<bool> stop{false};
    std::atomic<bool> logged{true};
    std::thread       thread;
    void end() {
      this->stop = true;
      if (this->thread.joinable()) { this->thread.join(); }
    }
    ~Busy() { end(); }
  } busy;
  busy.thread = std::thread([&]() {
    while (!busy.stop) {
      if (!p.log(1)) { busy.logged = false; }
    }
  });

  // the connection is closed with its reader still reading
  c.disconnect();
  EXPECT_TRUE(h.until([&]() { return h.connections.empty(); }));
  EXPECT_EQ(h.retired.readers.size(), size_t{1});

  // and others are served meanwhile
  TestRegistrar d(h);
  d.registerQueue(q);
  EXPECT_TRUE(h.until([&]() { return h.readers() == 1; }));
  EXPECT_TRUE(q.log(20 * TestProducer::queueSize));

  // the producer registers its queue again, on two connections: it gets no
  // second reader while the first has it
  TestRegistrar e(h), f(h);
  e.registerQueue(p);
  f.registerQueue(p);
  EXPECT_TRUE(h.until([&]() { return h.retired.deferred.size() == 2; }));
  EXPECT_EQ(h.readers(), size_t{1});
  EXPECT_EQ(h.retired.readers.size(), size_t{1});

  // (a registration is not kept for a connection that has closed)
  f.disconnect();
  EXPECT_TRUE(h.until([&]() { return h.retired.deferred.size() == 1; }));

  // when the producer stops, the reader ends and the queue is given its next one
  busy.end();
  EXPECT_TRUE(busy.logged.load());
  EXPECT_TRUE(h.until([&]() { return h.retired.readers.empty() && h.retired.deferred.empty() && h.readers() == 2; }));
  EXPECT_TRUE(p.log(20 * TestProducer::queueSize));
}

namespace {
// what a producer puts in its segment to describe a session of 'stmts'
std::vector<uint8_t> sessionDescription(const hobbes::storage::statements& stmts, uint32_t count) {
  std::vector<uint8_t> d;
  appendValue(&d, static_cast<uint32_t>(HSTORE_VERSION));
  appendValue(&d, static_cast<int>(hobbes::storage::Reliable));
  appendValue(&d, static_cast<int>(hobbes::storage::AutoCommit));
  appendValue(&d, count);
  for (const auto& s : stmts) {
    appendSized(&d, s.name);
    appendValue(&d, s.flags);
    appendSized(&d, s.fmtstr);
    appendSized(&d, s.file);
    appendValue(&d, s.line);
    appendValue(&d, s.id);
    appendSized(&d, s.type);
  }
  return d;
}

// the statements read from a description, or nothing if it is refused
bool describes(const std::vector<uint8_t>& d, hobbes::storage::statements* stmts) {
  int qos = -1, cm = -1;
  stmts->clear();
  try {
    hobbes::storage::readSessionDescription(hobbes::storage::reader::MetaData(d.data(), d.size()), &qos, &cm, stmts);
    return qos == static_cast<int>(hobbes::storage::Reliable) && cm == static_cast<int>(hobbes::storage::AutoCommit);
  } catch (std::exception&) {
    stmts->clear();
    return false;
  }
}
}

// The description of a session comes out of a producer's segment. It is read
// as far as its bytes go: one that ends before a field of a statement, or
// that counts more statements than it has, is refused, and no statement is
// made out of bytes that are not there.
TEST(Hog, ASessionDescriptionIsReadOnlyAsFarAsItsBytesGo) {
  using hobbes::storage::statement;
  using hobbes::storage::statements;

  // a statement that nothing was read into has numbers of its own, whatever was there before it
  {
    alignas(statement) unsigned char room[sizeof(statement)];
    memset(room, 0xff, sizeof(room));
    auto* s = new (room) statement;
    EXPECT_EQ(s->flags, uint64_t{0});
    EXPECT_EQ(s->line, uint32_t{0});
    EXPECT_EQ(s->id, uint32_t{0});
    s->~statement();
  }

  statements two(2);
  two[0].name = "first"; two[0].flags = 1; two[0].fmtstr = "$0"; two[0].file = "a.C"; two[0].line = 12; two[0].id = 0;
  hobbes::encode(hobbes::primty("long"), &two[0].type);
  two[1].name = ""; two[1].flags = 0; two[1].fmtstr = ""; two[1].file = ""; two[1].line = 0; two[1].id = 1; // (and nothing for its type)

  // what was written is what is read, texts of no bytes among it
  statements read;
  const std::vector<uint8_t> whole = sessionDescription(two, 2);
  EXPECT_TRUE(describes(whole, &read));
  EXPECT_TRUE(read == two);
  EXPECT_TRUE(describes(sessionDescription(statements(), 0), &read));
  EXPECT_TRUE(read.empty());

  // cut short anywhere, it describes nothing
  size_t taken = 0;
  for (size_t n = 0; n < whole.size(); ++n) {
    if (describes(std::vector<uint8_t>(whole.begin(), whole.begin() + static_cast<std::ptrdiff_t>(n)), &read) || !read.empty()) {
      ++taken;
    }
  }
  EXPECT_EQ(taken, size_t{0});

  // nor does one that counts statements it does not have: one, four, and as many as can be counted
  for (uint32_t count : {uint32_t{1}, uint32_t{4}, uint32_t{30000000}, uint32_t{0xffffffff}}) {
    EXPECT_TRUE(!describes(sessionDescription(statements(), count), &read));
    EXPECT_TRUE(read.empty());
  }
  EXPECT_TRUE(!describes(sessionDescription(two, 3), &read));
  EXPECT_TRUE(read.empty());

  // a text whose length is more than the bytes after it
  std::vector<uint8_t> longName = sessionDescription(statements(), 1);
  appendValue(&longName, static_cast<size_t>(-1));
  longName.resize(longName.size() + 64);
  EXPECT_TRUE(!describes(longName, &read));

  // (one that counts fewer than it has is the statements that it counts)
  EXPECT_TRUE(describes(sessionDescription(two, 1), &read));
  EXPECT_EQ(read.size(), size_t{1});
  EXPECT_TRUE(read[0] == two[0]);
}

TEST(Hog, QueueThatCannotBeReadEndsItsSessionAlone) {
  // neither the session nor what discards a failed session's queue can use
  // this one, and neither may throw
  TestProducer p("hogtqueue", hobbes::ty::prim("int"));
  auto qc = p.connect();
  reinterpret_cast<hobbes::storage::ShQueueHeader*>(qc.data)->count = 0;

  std::atomic<bool> conn{true};
  bool ran = false;
  hog::runQueueSession(p.group, qc, hobbes::storage::Platform, conn, [&](const hobbes::storage::QueueConnection& sqc) {
    ran = true;
    hog::recordLocalData(nullptr, sqc, "./", hobbes::storage::Platform, conn);
  });
  EXPECT_TRUE(ran);

  // (and the descriptor of the queue isn't left open)
  EXPECT_EQ(::fcntl(qc.shfd, F_GETFD), -1);
}

TEST(Hog, RefusedBatchSendSessionEndsAlone) {
  // This reader fails before it has an init message to send. Its sender used
  // to wait for one, so it has to be told that there won't be any.
  TempDir tmpDir("/tmp/hobbes-hog-send-XXXXXX");
  TestDestination dest;
  std::atomic<bool> finalized{false};

  TestProducer p("hogtsend", hobbes::ty::prim("int"), HSTORE_VERSION + 1);
  const auto mode = batchSendMode();
  TestReader r(p, [&](const hobbes::storage::QueueConnection& qc, std::atomic<bool>& conn) {
    hog::pushLocalData(qc, 0, p.group, tmpDir.str(), tmpDir.str(), p.id, hobbes::storage::Platform, mode, conn, [&]() { finalized = true; });
  });
  EXPECT_TRUE(p.log(20 * TestProducer::queueSize));
  r.disconnect();

  EXPECT_TRUE(dest.finished());
  EXPECT_EQ(dest.files.load(), 0);
  EXPECT_FALSE(finalized.load());
}

TEST(Hog, BatchSendSessionThatFailsLaterSendsWhatItRead) {
  for (const bool corrupt : {false, true}) {
    TempDir tmpDir("/tmp/hobbes-hog-send-XXXXXX");
    TestDestination dest;
    std::atomic<bool> finalized{false};

    TestProducer p("hogtsend", hobbes::ty::prim("int"));
    const auto mode = batchSendMode();
    TestReader r(p, [&](const hobbes::storage::QueueConnection& qc, std::atomic<bool>& conn) {
      hog::pushLocalData(qc, 0, p.group, tmpDir.str(), tmpDir.str(), p.id, hobbes::storage::Platform, mode, conn, [&]() { finalized = true; });
    });
    EXPECT_TRUE(p.log(30));
    if (corrupt) {
      EXPECT_TRUE(p.logCorruptPage());
      EXPECT_TRUE(p.log(20 * TestProducer::queueSize));
    }
    r.disconnect();

    // an init message, and at least one segment
    EXPECT_TRUE(dest.finished());
    EXPECT_TRUE(dest.files.load() >= 2);
    EXPECT_EQ(dest.badFiles.load(), 0);
    EXPECT_TRUE(dest.received == valuesUpTo(30));

    // recovery takes a session to be finished when this is called, and one that failed isn't
    EXPECT_EQ(finalized.load(), !corrupt);
  }
}

TEST(Hog, SessionAfterOneThatStoppedMidTransactionStartsWithTheNext) {
  // A producer that is disconnected while it logs registers its queue again.
  // If what read the queue before had taken the first pages of a transaction,
  // the rest of them is payload, which used to be read as a statement ID and
  // its value.
  for (const bool failed : {true, false}) {
    TempDir tmpDir("/tmp/hobbes-hog-partial-XXXXXX");
    std::unique_ptr<hog::SessionGroup, void (*)(hog::SessionGroup*)> sessions(hog::makeSessionGroup(true), &hog::destroySessionGroup);
    auto record = [&](const hobbes::storage::QueueConnection& qc, std::atomic<bool>& conn) {
      hog::recordLocalData(sessions.get(), qc, tmpDir.str() + "/", hobbes::storage::Platform, conn);
    };

    TestProducer p("hogtpart", hobbes::ty::prim("int"));
    {
      TestReader r(p, [&](const hobbes::storage::QueueConnection& qc, std::atomic<bool>& conn) {
        if (failed) { throw std::runtime_error("test failure"); }
        record(qc, conn);
      });
      // (more than the queue holds, so that some of it has been read by the time this returns)
      for (size_t i = 0; i < 2 * TestProducer::queueSize; ++i) {
        EXPECT_TRUE(p.logPart(555, false));
      }
    }
    TestReader r(p, record);
    for (size_t i = 0; i < 2 * TestProducer::queueSize; ++i) {
      EXPECT_TRUE(p.logPart(777, false));
    }
    EXPECT_TRUE(p.logPart(777, true));
    EXPECT_TRUE(p.log(30));
    r.disconnect();
    sessions.reset();

    EXPECT_TRUE(storedValues(tmpDir.str()) == valuesUpTo(30));
  }
}

TEST(Hog, ConsolidatedSessionThatFailsIsReplacedForOtherProducers) {
  // Producers of equally-typed data share a session and its file. An error
  // while storing a transaction ends the session and the producer that sent
  // it, but the others have to be able to go on.
  TempDir tmpDir("/tmp/hobbes-hog-shared-XXXXXX");
  std::unique_ptr<hog::SessionGroup, void (*)(hog::SessionGroup*)> sessions(hog::makeSessionGroup(true), &hog::destroySessionGroup);

  hobbes::storage::statements stmts(2);
  for (uint32_t i = 0; i < 2; ++i) {
    stmts[i].name  = i == 0 ? "x" : "y";
    stmts[i].flags = 0;
    stmts[i].line  = 0;
    stmts[i].id    = i;
    stmts[i].type  = hobbes::ty::encoding(i == 0 ? hobbes::ty::prim("int") : hobbes::ty::array(hobbes::ty::prim("int")));
  }
  auto connect = [&]() {
    return hog::appendStorageSession(sessions.get(), tmpDir.str() + "/", hobbes::storage::Reliable, hobbes::storage::AutoCommit, stmts);
  };
  auto store = [](const hog::ProcessTxnF& f, int x) {
    std::vector<uint8_t> bs;
    appendValue(&bs, uint32_t{0});
    appendValue(&bs, x);
    hobbes::storage::Transaction txn(bs.data(), bs.size());
    f(txn);
  };

  auto a = connect(), b = connect(), c = connect();
  store(a, 0);
  store(b, 1);

  // a transaction that the file would have to grow for
  std::vector<uint8_t> big;
  appendValue(&big, uint32_t{1});
  appendValue(&big, long{4 * 1024 * 1024});
  big.resize(big.size() + 4 * 1024 * 1024 * sizeof(int));
  {
    size_t size = 0;
    for (const auto& e : std::filesystem::directory_iterator(tmpDir.str())) { size = std::max<size_t>(size, e.file_size()); }
    FileSizeLimit full(size);
    hobbes::storage::Transaction txn(big.data(), big.size());
    EXPECT_EXCEPTION(a(txn));
  }

  for (int i = 2; i < 10; ++i) {
    store(i % 2 == 0 ? b : c, i);
  }
  store(connect(), 10);

  a = b = c = hog::ProcessTxnF();
  sessions.reset();

  // (the file that failed, and one that everybody else moved to)
  EXPECT_TRUE(storedValues(tmpDir.str(), 2) == valuesUpTo(11));
}

TEST(Hog, BatchSendSessionThatCannotWriteItsFilesFails) {
  // Nothing noticed that a session's data wasn't written to disk to be sent,
  // and it went on as if it had been
  enum Cause { noCurrentFile, diskFull, noDestinationDir };
  for (const Cause cause : {noCurrentFile, diskFull, noDestinationDir}) {
    // (larger than the stat file, which every test writes to)
    const size_t limit = 4 * 1024 * 1024;
    std::unique_ptr<FileSizeLimit> full(cause == diskFull ? new FileSizeLimit(limit) : nullptr);
    TempDir tmpDir("/tmp/hobbes-hog-send-XXXXXX");
    const std::string current = tmpDir.str() + "/.current.hstore.transactions";
    const std::string destDir = tmpDir.str() + "/test:1";
    if (cause == noCurrentFile) {
      EXPECT_TRUE(std::filesystem::create_directory(current));
    }

    TestDestination dest;
    std::atomic<bool> finalized{false}, threw{false};
    TestProducer p("hogtsend", hobbes::ty::prim("int"));
    auto mode = batchSendMode();
    if (cause == diskFull) {
      mode.batchsendtime = 0; // (all in one file)
    }
    TestReader r(p, [&](const hobbes::storage::QueueConnection& qc, std::atomic<bool>& conn) {
      try {
        hog::pushLocalData(qc, 0, p.group, tmpDir.str(), tmpDir.str(), p.id, hobbes::storage::Platform, mode, conn, [&]() { finalized = true; });
      } catch (const std::exception&) {
        threw = true;
        throw;
      }
    });
    if (cause == noDestinationDir) {
      // (the init message has been sent once it has been written)
      const auto deadline = std::chrono::steady_clock::now() + std::chrono::minutes(1);
      while (dest.files == 0 && std::chrono::steady_clock::now() < deadline) {
        std::this_thread::sleep_for(std::chrono::milliseconds(10));
      }
      EXPECT_EQ(dest.files.load(), 1);
      std::filesystem::remove_all(destDir);
    }
    EXPECT_TRUE(cause == diskFull ? p.logNoise(limit / 200) : p.log(20 * TestProducer::queueSize));
    r.disconnect();

    EXPECT_TRUE(threw.load());
    EXPECT_TRUE(dest.finished());
    EXPECT_FALSE(finalized.load());

    // what was read, and could be kept, was kept
    if (cause == noDestinationDir) {
      const auto kept = segmentFileValues(current);
      EXPECT_FALSE(kept.empty());
      EXPECT_TRUE(kept == valuesUpTo(static_cast<int>(kept.size())));
    }
  }
}

// read the (empty) queue of a batchsend session that an earlier hog left in
// 'dir', as recovery does, until what is left there has been sent
// Returns false if reading the queue failed, as it does if it isn't 'readable'.
bool recoverBatchSendSession(const std::string& dir, TestDestination* dest, bool readable = true, const std::vector<std::string>& sendto = {"test:1"}) {
  useOwnStatFile();
  std::atomic<bool> finalized{false}, conn{false};
  TestProducer p("hogtrecv", hobbes::ty::prim("int"), readable ? HSTORE_VERSION : HSTORE_VERSION + 1);
  const auto qc   = p.connect();
  auto       mode = batchSendMode();
  mode.sendto = sendto;
  bool threw = false;
  try {
    hog::pushLocalData(qc, 0, p.group, dir, dir, p.id, hobbes::storage::Platform, mode, conn, [&]() { finalized = true; });
  } catch (const std::exception&) {
    threw = true;
  }
  EXPECT_TRUE(dest->finished());
  EXPECT_EQ(dest->badFiles.load(), 0);
  EXPECT_EQ(finalized.load(), !threw);
  return !threw;
}

TEST(Hog, RecoveredBatchSendSessionSendsWhatWasLeft) {
  // A hog that was killed leaves segments that it hadn't sent, and a file of
  // transactions that it was still writing. That file used to be deleted: it
  // was published by the name of the last segment, or of the init message,
  // and nothing noticed that they existed.
  enum Left { noSegment, segment, samePublished };
  for (const Left left : {noSegment, segment, samePublished}) {
    for (const bool readable : {true, false}) {
      TempDir tmpDir("/tmp/hobbes-hog-recover-XXXXXX");
      const std::string current = tmpDir.str() + "/.current.hstore.transactions";
      const std::string destDir = tmpDir.str() + "/test:1";
      EXPECT_TRUE(std::filesystem::create_directory(destDir));
      std::ofstream(destDir + "/init.gz") << "init";
      int x = 0;
      if (left != noSegment) {
        makeSegment(destDir + "/segment-0000000005.gz", 0, 10);
        x = 10;
      }
      if (left == samePublished) {
        // (an earlier version of hog was killed between giving the file its new name and removing the old one)
        EXPECT_EQ(link((destDir + "/segment-0000000005.gz").c_str(), current.c_str()), 0);
      } else {
        makeSegment(current, x, x + 10, true);
        x += 10;
      }

      TestDestination dest;
      EXPECT_EQ(recoverBatchSendSession(tmpDir.str(), &dest, readable), readable);
      EXPECT_TRUE(dest.received == valuesUpTo(x));
    }
  }
}

TEST(Hog, RecoveryLeavesFilesThatWereGivenToADestination) {
  // A file is published by giving it another name, so if hog is killed before
  // the first one is gone, then emptying the file by that name to start over
  // also empties what the destination was given. The segments that came after
  // an empty init message could never be sent.
  TempDir tmpDir("/tmp/hobbes-hog-linked-XXXXXX");
  const std::string destDir = tmpDir.str() + "/test:1";
  const std::string init    = destDir + "/init.gz";
  const std::string segment = destDir + "/segment-0000000001.gz";
  EXPECT_TRUE(std::filesystem::create_directory(destDir));
  std::ofstream(init) << "init";
  makeSegment(segment, 0, 10);
  EXPECT_EQ(link(init.c_str(), (tmpDir.str() + "/.init.hstore.transactions").c_str()), 0);
  EXPECT_EQ(link(segment.c_str(), (tmpDir.str() + "/.salvaged.hstore.transactions").c_str()), 0);
  makeSegment(tmpDir.str() + "/.current.hstore.transactions", 10, 20, true);

  TestDestination dest;
  EXPECT_FALSE(recoverBatchSendSession(tmpDir.str(), &dest, false));
  EXPECT_TRUE(contents(init) == "init");
  EXPECT_TRUE(dest.received == valuesUpTo(20));
}

TEST(Hog, BatchSendPublishingGoesOnFromWhereItWasStopped) {
  // While the current file exists nobody has been given it, whatever pending
  // names it has already, and once it is gone everybody has it by such a name
  const std::vector<std::string> hosts = {"a:1", "b:1"};
  enum Stopped { linking, renaming };
  for (const Stopped stopped : {linking, renaming}) {
    TempDir tmpDir("/tmp/hobbes-hog-pending-XXXXXX");
    const std::string current = tmpDir.str() + "/.current.hstore.transactions";
    for (const auto& h : hosts) {
      EXPECT_TRUE(std::filesystem::create_directory(tmpDir.str() + "/" + h));
      std::ofstream(tmpDir.str() + "/" + h + "/init.gz") << "init";
    }
    makeSegment(current, 0, 10);
    if (stopped == linking) {
      EXPECT_EQ(link(current.c_str(), (tmpDir.str() + "/a:1/.pending.segment-0000000003.gz").c_str()), 0);
    } else {
      EXPECT_EQ(link(current.c_str(), (tmpDir.str() + "/a:1/segment-0000000003.gz").c_str()), 0);
      EXPECT_EQ(rename(current.c_str(), (tmpDir.str() + "/b:1/.pending.segment-0000000003.gz").c_str()), 0);
    }

    TestDestination dest;
    EXPECT_TRUE(recoverBatchSendSession(tmpDir.str(), &dest, true, hosts));
    for (const auto& h : hosts) {
      EXPECT_TRUE(dest.receivedBy[h] == valuesUpTo(10));
    }
  }
}

TEST(Hog, SalvagedTransactionsAreSentOnce) {
  // What was salvaged has to replace the file that it came from before anybody
  // is given it. It used to be published while that file was still there, and
  // if hog was killed then, the next one salvaged and sent it all again.
  // (Here publishing fails, to see what there is at that point.)
  if (geteuid() == 0) { return; } // (who can write to any directory)
  TempDir tmpDir("/tmp/hobbes-hog-salvage-XXXXXX");
  const std::string current = tmpDir.str() + "/.current.hstore.transactions";
  const std::string destDir = tmpDir.str() + "/test:1";
  EXPECT_TRUE(std::filesystem::create_directory(destDir));
  std::ofstream(destDir + "/init.gz") << "init";
  makeSegment(current, 0, 10, true);

  useOwnStatFile();
  EXPECT_EQ(chmod(destDir.c_str(), S_IRUSR | S_IXUSR), 0);
  {
    std::atomic<bool> conn{false};
    TestProducer p("hogtrecv", hobbes::ty::prim("int"));
    const auto qc = p.connect();
    const auto mode = batchSendMode();
    EXPECT_EXCEPTION(hog::pushLocalData(qc, 0, p.group, tmpDir.str(), tmpDir.str(), p.id, hobbes::storage::Platform, mode, conn));
  }
  EXPECT_EQ(chmod(destDir.c_str(), S_IRWXU), 0);
  EXPECT_TRUE(segmentFileValues(current) == valuesUpTo(10));
  EXPECT_FALSE(std::filesystem::exists(tmpDir.str() + "/.salvaged.hstore.transactions"));

  TestDestination dest;
  EXPECT_TRUE(recoverBatchSendSession(tmpDir.str(), &dest));
  EXPECT_TRUE(dest.received == valuesUpTo(10));
}

TEST(Hog, BatchSendSegmentsAreSentInTheOrderOfTheirNumbers) {
  // They were sent in the order in which their files had last changed, and
  // a file changes when it is removed for another destination
  TempDir tmpDir("/tmp/hobbes-hog-order-XXXXXX");
  const std::string destDir = tmpDir.str() + "/test:1";
  EXPECT_TRUE(std::filesystem::create_directory(destDir));
  std::ofstream(destDir + "/init.gz") << "init";
  for (int i = 0; i < 12; ++i) {
    makeSegment(destDir + "/segment-00000000" + (i < 10 ? "0" : "") + std::to_string(i) + ".gz", i, i + 1);
  }
  std::this_thread::sleep_for(std::chrono::milliseconds(1100)); // (these times were compared in seconds)
  const std::string other = tmpDir.str() + "/other";
  EXPECT_EQ(link((destDir + "/segment-0000000000.gz").c_str(), other.c_str()), 0);
  EXPECT_EQ(unlink(other.c_str()), 0);

  TestDestination dest;
  EXPECT_TRUE(recoverBatchSendSession(tmpDir.str(), &dest));
  EXPECT_TRUE(dest.received == valuesUpTo(12));
}

TEST(Hog, UnreadableBatchSendFilesAreAllKept) {
  TempDir tmpDir("/tmp/hobbes-hog-unreadable-XXXXXX");
  const std::string current = tmpDir.str() + "/.current.hstore.transactions";
  EXPECT_TRUE(std::filesystem::create_directory(tmpDir.str() + "/test:1"));
  std::ofstream(tmpDir.str() + "/test:1/init.gz") << "init";
  for (const std::string text : {"one", "two"}) {
    std::ofstream(current) << text;
    TestDestination dest;
    EXPECT_TRUE(recoverBatchSendSession(tmpDir.str(), &dest));
    EXPECT_TRUE(dest.received.empty());
  }
  EXPECT_TRUE(contents(current + ".unreadable") == "one");
  EXPECT_TRUE(contents(current + ".unreadable.2") == "two");
}

TEST(Hog, BatchSendSessionsDoNotShareADirectory) {
  // a session's directory is named after a thread, and thread IDs are reused
  TempDir tmpDir("/tmp/hobbes-hog-dirs-XXXXXX");
  const hobbes::storage::ProcThread id(12, 34);
  const std::string group = tmpDir.str() + "/group";
  EXPECT_TRUE(hog::makeSessionDir(group, id) == group + "/tmp_12-34/");
  EXPECT_TRUE(hog::makeSessionDir(group, id) == group + "/tmp_12-34.2/");
  EXPECT_TRUE(hog::makeSessionDir(group, id) == group + "/tmp_12-34.3/");
  EXPECT_TRUE(std::filesystem::is_directory(group + "/tmp_12-34.3"));
}

// ---------------------------------------------------------------------------
// Start-up recovery: which reader and sender of a session go together, and
// which of them are still to be finished (bin/hog/recovery.H). These work on
// lists of stat records made here, as they would be read from one session's
// part of a hogstat.db.
// ---------------------------------------------------------------------------
namespace {

using RecoveryPairs = std::vector<hog::ReaderSenderPairing::Pair>;

struct StatRecords {
  std::vector<hog::ReaderRegistration> readers;
  std::vector<hog::SenderRegistration> senders;
  std::vector<hog::SenderState>        states;
  std::vector<hog::SessionRecovered>   recovered;

  // (thread ids are of the one process 1, and the session's hash is 1)
  static hobbes::storage::ProcThread thread(uint64_t tid) { return hobbes::storage::ProcThread(1, tid); }

  // a reader with thread id 'tid' registers the queue of group 'group' at time 't'
  StatRecords& reader(int64_t t, uint64_t tid, const std::string& group) {
    this->readers.push_back(hog::ReaderRegistration{hobbes::datetimeT(t), 1, hobbes::storage::ProcThread(2, this->readers.size()), thread(tid), "/" + group + ".queue", group});
    return *this;
  }
  // the sender with thread id 'tid' of the reader with thread id 'readerTid' registers at time 't'
  StatRecords& sender(int64_t t, uint64_t readerTid, uint64_t tid) {
    this->senders.push_back(hog::SenderRegistration{hobbes::datetimeT(t), 1, thread(readerTid), thread(tid), "dir" + std::to_string(this->senders.size()) + "/", {}});
    return *this;
  }
  StatRecords& state(int64_t t, uint64_t tid, hog::SenderStatus::Enum status) {
    this->states.push_back(hog::SenderState{hobbes::datetimeT(t), 1, thread(tid), status});
    return *this;
  }
  // a sender logs that it waits, starts and (if 'closed') has sent everything, from time 't' on
  StatRecords& ran(int64_t t, uint64_t tid, bool closed) {
    state(t, tid, hog::SenderStatus::Enum::Suspended);
    state(t + 1, tid, hog::SenderStatus::Enum::Started);
    return closed ? state(t + 2, tid, hog::SenderStatus::Enum::Closed) : *this;
  }
  // a later hog logs that it has finished a sender, with 'original' for the time that it keeps
  StatRecords& recoveredSender(uint64_t readerTid, uint64_t tid, int64_t original) {
    this->recovered.push_back(hog::SessionRecovered{hobbes::datetimeT(1000000), 1, thread(tid), thread(readerTid), hobbes::datetimeT(original)});
    return *this;
  }

  hog::SessionRecoveryPlan plan() const {
    return hog::planSessionRecovery(this->readers, this->senders, this->states, this->recovered);
  }
  hog::ReaderSenderPairing pairing() const {
    return hog::pairSendersWithReaders(this->readers, this->senders);
  }

  // What recovery decided before it took thread ids to repeat: a sender went
  // with every reader that had its reader id, it was closed if the last state
  // with its id said so, and recovered if any record had its ids.
  RecoveryPairs formerPlan() const {
    RecoveryPairs r;
    for (size_t s = 0; s < this->senders.size(); ++s) {
      const auto& sr = this->senders[s];
      bool done = false;
      for (const auto& st : this->states) {
        if (st.id == sr.senderId) { done = st.status.value == hog::SenderStatus::Enum::Closed; }
      }
      for (const auto& rec : this->recovered) {
        if (rec.senderId == sr.senderId && rec.readerId == sr.readerId) { done = true; }
      }
      for (size_t rd = 0; rd < this->readers.size() && !done; ++rd) {
        if (this->readers[rd].readerId == sr.readerId) { r.emplace_back(rd, s); }
      }
    }
    return r;
  }
};

const int64_t sessionStart = 5; // (what a hog from before logged as the time of a session that it recovered)

}

TEST(Hog, RecoveryWithNoThreadIdUsedTwiceDecidesAsBefore) {
  // one that closed, one that was sending, one that never logged a state
  StatRecords three;
  three.reader(10, 11, "a").sender(11, 11, 21).ran(12, 21, true)
       .reader(20, 12, "b").sender(21, 12, 22).ran(22, 22, false)
       .reader(30, 13, "c").sender(31, 13, 23);
  EXPECT_TRUE(three.plan().recover == RecoveryPairs({{1, 1}, {2, 2}}));
  EXPECT_TRUE(three.plan().recover == three.formerPlan());
  EXPECT_TRUE(three.plan().leftInPlace.empty());

  // one of them was recovered by a hog from before, and then the other by this one
  three.recoveredSender(12, 22, sessionStart);
  EXPECT_TRUE(three.plan().recover == RecoveryPairs({{2, 2}}));
  EXPECT_TRUE(three.plan().recover == three.formerPlan());
  three.recoveredSender(13, 23, 31);
  EXPECT_TRUE(three.plan().recover.empty());
  EXPECT_TRUE(three.formerPlan().empty());

  // the senders registered in another order than their readers, the clock was
  // set back before one sender registered and again before it logged its
  // states, a reader has no sender (as all in local mode), and a sender has
  // no reader in the file
  StatRecords odd;
  odd.reader(10, 11, "a").reader(20, 12, "b").reader(30, 13, "c").reader(40, 14, "d")
     .sender(21, 12, 22).sender(11, 11, 21).sender(5, 13, 23).sender(50, 19, 29)
     .ran(22, 22, true).ran(12, 21, false).ran(1, 23, true);
  EXPECT_TRUE(odd.plan().recover == RecoveryPairs({{0, 1}}));
  EXPECT_TRUE(odd.plan().recover == odd.formerPlan());
  EXPECT_TRUE(odd.plan().leftInPlace == std::vector<size_t>({3})); // (nothing was said about this one before)

  StatRecords oddOpen;
  oddOpen.reader(30, 13, "c").sender(5, 13, 23).ran(1, 23, false);
  EXPECT_TRUE(oddOpen.plan().recover == RecoveryPairs({{0, 0}}));
  EXPECT_TRUE(oddOpen.plan().recover == oddOpen.formerPlan());

  // and whatever a session without a repeated id has in it
  std::mt19937 rng(20261224);
  const auto upTo = [&rng](int n) { return static_cast<int>(rng() % static_cast<unsigned>(n)); };
  size_t twins = 0;
  for (size_t i = 0; i < 2000; ++i) {
    StatRecords x;
    std::vector<uint64_t> twinSenders; // the ids of senders that have a reader with another sender
    const int n = 1 + upTo(6);
    for (int k = 0; k < n; ++k) {
      const uint64_t rid = 100 + static_cast<uint64_t>(k), sid = 200 + static_cast<uint64_t>(k);
      const int64_t  t   = 10 + upTo(50);
      const bool hasReader = upTo(8) != 0, hasSender = upTo(8) != 0;
      if (hasReader) { x.reader(10 + upTo(50), rid, "g" + std::to_string(k)); }
      if (hasSender) { x.sender(t, rid, sid); }
      if (hasSender && upTo(10) == 0) {
        // A second sender, with an id of its own, names the same reader (no
        // hog logs this without an id used twice, but a file can have it).
        // Both were read for before. Now neither is: a reader starts one sender.
        x.sender(10 + upTo(50), rid, sid + 100);
        if (upTo(2) == 0) { x.ran(10 + upTo(50), sid + 100, upTo(2) == 0); }
        if (hasReader) {
          twinSenders.push_back(sid);
          twinSenders.push_back(sid + 100);
        }
      }
      switch (upTo(4)) {
      case 0: break;
      case 1: x.ran(10 + upTo(50), sid, true); break;
      case 2: x.ran(10 + upTo(50), sid, false); break;
      default: x.ran(10 + upTo(50), sid, true).state(10 + upTo(50), sid, hog::SenderStatus::Enum::Started); break;
      }
      switch (upTo(6)) {
      case 0: x.recoveredSender(rid, sid, sessionStart); break;
      case 1: x.recoveredSender(rid, sid, t); break;
      case 2: x.recoveredSender(rid, sid + 1, t); break; // (not for this sender)
      default: break;
      }
    }
    std::shuffle(x.readers.begin(), x.readers.end(), rng);
    std::shuffle(x.senders.begin(), x.senders.end(), rng);
    std::shuffle(x.states.begin(), x.states.end(), rng);

    const auto isTwin = [&](size_t s) {
      return std::find(twinSenders.begin(), twinSenders.end(), x.senders[s].senderId.second) != twinSenders.end();
    };
    RecoveryPairs expected;
    std::vector<size_t> expectedLeft;
    for (const auto& p : x.formerPlan()) {
      if (isTwin(p.second)) {
        expectedLeft.push_back(p.second);
      } else {
        expected.push_back(p);
      }
    }
    twins += expectedLeft.size();

    const auto plan = x.plan();
    EXPECT_TRUE(plan.recover == expected);
    for (const size_t s : expectedLeft) {
      EXPECT_TRUE(std::find(plan.leftInPlace.begin(), plan.leftInPlace.end(), s) != plan.leftInPlace.end());
    }
    for (const size_t s : plan.leftInPlace) {
      // (the others that are left have no reader in the file, and nothing was done about them before either)
      EXPECT_TRUE(isTwin(s) || std::none_of(x.readers.begin(), x.readers.end(), [&](const hog::ReaderRegistration& r) { return r.readerId == x.senders[s].readerId; }));
    }
  }
  EXPECT_TRUE(twins > 50);
}

TEST(Hog, RecoveryOfSessionsWithReusedThreadIdsFindsWhatWasLeft) {
  // Sessions as hog logs them, one after another with a clock that goes
  // forward, a few thread ids used over and over for readers and for senders:
  // recovery is for the senders that had not closed and were not recovered
  // yet, each with its own reader
  std::mt19937 rng(20261225);
  const auto upTo = [&rng](int n) { return static_cast<int>(rng() % static_cast<unsigned>(n)); };
  size_t reusedAndStateless = 0;
  for (size_t i = 0; i < 2000; ++i) {
    StatRecords x;
    RecoveryPairs unfinished;
    std::vector<uint64_t> senderIds;
    int64_t t = 10;
    const int n = 1 + upTo(12);
    for (int k = 0; k < n; ++k) {
      const uint64_t rid = 100 + static_cast<uint64_t>(upTo(3)), sid = 200 + static_cast<uint64_t>(upTo(3));
      x.reader(t += 1 + upTo(3), rid, "g" + std::to_string(k));
      if (upTo(6) == 0) { continue; } // (a reader that started no sender)

      const int64_t registered = (t += upTo(3)); // (maybe at the time of its reader)
      x.sender(registered, rid, sid);
      const int ending = upTo(4); // nothing logged, sending, closed, closed and then recovered all the same
      if (ending == 0 && std::find(senderIds.begin(), senderIds.end(), sid) != senderIds.end()) { ++reusedAndStateless; }
      senderIds.push_back(sid);
      if (ending != 0) {
        x.state(t += upTo(2), sid, hog::SenderStatus::Enum::Suspended);
        x.state(t += upTo(2), sid, hog::SenderStatus::Enum::Started);
      }
      if (ending >= 2) {
        x.state(t += upTo(2), sid, hog::SenderStatus::Enum::Closed);
      }
      if (ending < 2) {
        if (upTo(3) == 0) {
          x.recoveredSender(rid, sid, registered);
        } else {
          unfinished.emplace_back(x.readers.size() - 1, x.senders.size() - 1);
        }
      } else if (ending == 3) {
        x.recoveredSender(rid, sid, registered);
      }
      t += 1; // (the next registration with an id is after the last state of the one before)
    }
    const auto plan = x.plan();
    EXPECT_TRUE(plan.recover == unfinished);
    EXPECT_TRUE(plan.leftInPlace.empty());
    EXPECT_EQ(x.pairing().pairs.size(), x.senders.size());
  }
  EXPECT_TRUE(reusedAndStateless > 100);
}

TEST(Hog, RecoveryPairsASenderWithTheReaderThatStartedIt) {
  // The reader of group 'a' ended, and the reader of group 'b' was given its
  // thread id, and its sender the id of the first one's sender. The first
  // sender had sent everything, the second was sending when hog was killed.
  // Each sender was paired with both readers, so both groups' queues were
  // read into both directories, and the first sender counted as unfinished.
  StatRecords once;
  once.reader(10, 7, "a").sender(11, 7, 8).ran(12, 8, true)
      .reader(50, 7, "b").sender(51, 7, 8).ran(52, 8, false);
  EXPECT_TRUE(once.pairing().pairs == RecoveryPairs({{0, 0}, {1, 1}}));
  EXPECT_TRUE(once.pairing().unpaired.empty());
  EXPECT_TRUE(once.plan().recover == RecoveryPairs({{1, 1}}));
  EXPECT_TRUE(once.plan().leftInPlace.empty());
  EXPECT_TRUE(once.formerPlan() == RecoveryPairs({{0, 0}, {1, 0}, {0, 1}, {1, 1}}));

  // The other way around, the first had not sent what it had (its reader
  // failed, say) and the second had: nothing was recovered.
  StatRecords reversed;
  reversed.reader(10, 7, "a").sender(11, 7, 8).ran(12, 8, false)
          .reader(50, 7, "b").sender(51, 7, 8).ran(52, 8, true);
  EXPECT_TRUE(reversed.plan().recover == RecoveryPairs({{0, 0}}));
  EXPECT_TRUE(reversed.formerPlan().empty());

  // An id used several times, the senders' ids repeating in another pattern
  // than the readers', with a reader of another id in between, a reader that
  // started no sender, and the states of the senders logged late
  StatRecords many;
  many.reader(10, 7, "a").sender(11, 7, 8)
      .reader(20, 7, "b").sender(21, 7, 9)
      .reader(25, 3, "x").sender(26, 3, 4)
      .reader(30, 7, "c")
      .reader(40, 7, "d").sender(41, 7, 8)
      .reader(50, 7, "e").sender(51, 7, 9)
      .ran(12, 8, false).ran(22, 9, true).ran(27, 4, false).ran(42, 8, true).ran(52, 9, false);
  EXPECT_TRUE(many.pairing().pairs == RecoveryPairs({{0, 0}, {1, 1}, {2, 2}, {4, 3}, {5, 4}}));
  EXPECT_TRUE(many.pairing().unpaired.empty());
  EXPECT_TRUE(many.plan().recover == RecoveryPairs({{0, 0}, {2, 2}, {5, 4}}));
  EXPECT_TRUE(many.plan().leftInPlace.empty());
  EXPECT_FALSE(many.formerPlan() == many.plan().recover);
  EXPECT_EQ(many.formerPlan().size(), size_t(11)); // (the two with the sender id that closed last, none; the two with the other one, all 5 readers of their id each)

  // the states of an id in the order of the file, not of their times: the
  // last one logged between two registrations is the one that counts
  StatRecords late;
  late.reader(10, 7, "a").sender(11, 7, 8).state(14, 8, hog::SenderStatus::Enum::Closed).state(13, 8, hog::SenderStatus::Enum::Started)
      .reader(50, 7, "b").sender(51, 7, 8).state(52, 8, hog::SenderStatus::Enum::Closed);
  EXPECT_TRUE(late.plan().recover == RecoveryPairs({{0, 0}}));
}

TEST(Hog, RecoveryIsRecordedForOneSenderOfAnId) {
  // two senders with the same ids were both left unfinished
  StatRecords both;
  both.reader(10, 7, "a").sender(11, 7, 8).ran(12, 8, false)
      .reader(50, 7, "b").sender(51, 7, 8).ran(52, 8, false);
  EXPECT_TRUE(both.plan().recover == RecoveryPairs({{0, 0}, {1, 1}}));

  // the recovery of one of them used to count for both
  StatRecords first = both;
  first.recoveredSender(7, 8, 11);
  EXPECT_TRUE(first.plan().recover == RecoveryPairs({{1, 1}}));
  EXPECT_TRUE(first.formerPlan().empty());

  StatRecords second = both;
  second.recoveredSender(7, 8, 51);
  EXPECT_TRUE(second.plan().recover == RecoveryPairs({{0, 0}}));

  second.recoveredSender(7, 8, 11);
  EXPECT_TRUE(second.plan().recover.empty());

  // a record that a hog from before wrote says nothing of which one it was,
  // and still counts for both
  StatRecords before = both;
  before.recoveredSender(7, 8, sessionStart);
  EXPECT_TRUE(before.plan().recover.empty());
  EXPECT_TRUE(before.formerPlan().empty());

  // (a record of other ids counts for neither)
  StatRecords other = both;
  other.recoveredSender(7, 9, 11).recoveredSender(6, 8, 51);
  EXPECT_TRUE(other.plan().recover == RecoveryPairs({{0, 0}, {1, 1}}));
}

TEST(Hog, RecoveryDoesNotGuessAReaderWhenTheClockWasSetBack) {
  // set back between two sessions with one id: each sender still follows its reader
  StatRecords between;
  between.reader(100, 7, "a").sender(101, 7, 8).ran(102, 8, false)
         .reader(40, 7, "b").sender(41, 7, 9).ran(42, 9, false);
  EXPECT_TRUE(between.plan().recover == RecoveryPairs({{0, 0}, {1, 1}}));

  // set back between a reader's registration and its sender's, with the id
  // used again later: the first sender could be either reader's, so it is
  // left, and then the times can't be trusted for the second one either
  StatRecords within;
  within.reader(100, 7, "a").sender(95, 7, 8).ran(96, 8, false)
        .reader(200, 7, "b").sender(201, 7, 9).ran(202, 9, false)
        .reader(150, 5, "c").sender(151, 5, 4).ran(152, 4, false);
  EXPECT_TRUE(within.pairing().pairs == RecoveryPairs({{2, 2}}));
  EXPECT_TRUE(within.pairing().unpaired == std::vector<size_t>({0, 1}));
  EXPECT_TRUE(within.plan().recover == RecoveryPairs({{2, 2}})); // (another id's are not in doubt)
  EXPECT_TRUE(within.plan().leftInPlace == std::vector<size_t>({0, 1}));

  // This is why: the second reader registered where the times make it the
  // first one. Its sender was given the first reader, whose own sender had
  // none, so group a's queue was read into b's directory and b's not at all.
  StatRecords crossed;
  crossed.reader(91, 8, "a").sender(88, 8, 1).ran(89, 1, false)
         .reader(90, 8, "b").sender(91, 8, 2).ran(92, 2, false);
  EXPECT_TRUE(crossed.pairing().pairs.empty());
  EXPECT_TRUE(crossed.pairing().unpaired == std::vector<size_t>({0, 1}));
  EXPECT_TRUE(crossed.plan().recover.empty());
  EXPECT_TRUE(crossed.plan().leftInPlace == std::vector<size_t>({0, 1}));

  // (a sender that had closed is not reported as left)
  StatRecords withinClosed;
  withinClosed.reader(100, 7, "a").sender(95, 7, 8).ran(96, 8, true)
              .reader(200, 7, "b").sender(201, 7, 9).ran(202, 9, false);
  EXPECT_TRUE(withinClosed.plan().recover.empty());
  EXPECT_TRUE(withinClosed.plan().leftInPlace == std::vector<size_t>({1}));

  // A KNOWN LIMIT: the clock was set back after a sender registered, and a
  // reader that then got its reader's id started no sender (its session
  // failed first). By the times the sender has one reader and no rival for
  // it, the wrong one: group b's queue is read into a's directory. Nothing in
  // the records tells this from a reader with no sender followed by a reader
  // with one, so it is not caught (see pairSendersWithReaders).
  StatRecords noSender;
  noSender.reader(100, 7, "a").sender(110, 7, 8).ran(111, 8, false)
          .reader(105, 7, "b");
  EXPECT_TRUE(noSender.plan().recover == RecoveryPairs({{1, 0}}));
  EXPECT_TRUE(noSender.plan().leftInPlace.empty());

  // with one reader of the id there is nothing to guess (and this is what was done before)
  StatRecords sole;
  sole.reader(100, 7, "a").sender(95, 7, 8).ran(96, 8, false);
  EXPECT_TRUE(sole.plan().recover == RecoveryPairs({{0, 0}}));
  EXPECT_TRUE(sole.plan().recover == sole.formerPlan());

  // the clock was put forward and back so that two senders follow one reader
  // by their times: a reader starts one sender, so neither is read for
  StatRecords contested;
  contested.reader(100, 7, "a").sender(101, 7, 8).ran(102, 8, false)
           .reader(500, 7, "b").sender(120, 7, 9).ran(121, 9, false);
  EXPECT_TRUE(contested.pairing().pairs.empty());
  EXPECT_TRUE(contested.plan().recover.empty());
  EXPECT_TRUE(contested.plan().leftInPlace == std::vector<size_t>({0, 1}));
  EXPECT_EQ(contested.formerPlan().size(), size_t(4));

  // a sender id used again after the clock was set back: the times leave the
  // first sender no state, so it is recovered again though it had closed, and
  // the second is judged by the last state in the file, which is its own
  StatRecords senderId;
  senderId.reader(100, 7, "a").sender(101, 7, 8).ran(102, 8, true)
          .reader(40, 6, "b").sender(41, 6, 8).ran(42, 8, false);
  EXPECT_TRUE(senderId.plan().recover == RecoveryPairs({{0, 0}, {1, 1}}));

  StatRecords senderIdClosed;
  senderIdClosed.reader(100, 7, "a").sender(101, 7, 8).ran(102, 8, false)
                .reader(40, 6, "b").sender(41, 6, 8).ran(42, 8, true);
  EXPECT_TRUE(senderIdClosed.plan().recover == RecoveryPairs({{0, 0}}));
}

TEST(Hog, RecoveryWithRegistrationsAtTheSameTime) {
  // a sender that registers at the time of its reader follows it
  StatRecords same;
  same.reader(10, 7, "a").sender(10, 7, 8).ran(10, 8, false)
      .reader(20, 7, "b").sender(20, 7, 8).state(20, 8, hog::SenderStatus::Enum::Closed);
  EXPECT_TRUE(same.plan().recover == RecoveryPairs({{0, 0}}));

  // (a state at the time of the next registration of its id is the next sender's)
  StatRecords edge;
  edge.reader(10, 7, "a").sender(11, 7, 8).ran(12, 8, true)
      .reader(20, 7, "b").sender(21, 7, 8).state(21, 8, hog::SenderStatus::Enum::Suspended);
  EXPECT_TRUE(edge.plan().recover == RecoveryPairs({{1, 1}}));

  // of two readers with one id and one time, a sender follows the one logged last
  StatRecords twoReaders;
  twoReaders.reader(10, 7, "a").reader(10, 7, "b").sender(12, 7, 8);
  EXPECT_TRUE(twoReaders.pairing().pairs == RecoveryPairs({{1, 0}}));

  // and if each had a sender, there is no telling them apart: neither is read for
  twoReaders.sender(12, 7, 9);
  EXPECT_TRUE(twoReaders.pairing().pairs.empty());
  EXPECT_TRUE(twoReaders.pairing().unpaired == std::vector<size_t>({0, 1}));
  EXPECT_TRUE(twoReaders.plan().recover.empty());
  EXPECT_TRUE(twoReaders.plan().leftInPlace == std::vector<size_t>({0, 1}));

  // two senders with one id and one time: the first has no time of its own,
  // so it is taken not to have closed, and the second is judged by the last
  // state in the file
  StatRecords twoSenders;
  twoSenders.reader(10, 7, "a").sender(20, 7, 8).ran(20, 8, true)
            .reader(15, 6, "b").sender(20, 6, 8).ran(22, 8, false);
  EXPECT_FALSE(hog::senderWasClosed(twoSenders.senders, twoSenders.states, 0));
  EXPECT_FALSE(hog::senderWasClosed(twoSenders.senders, twoSenders.states, 1));
  twoSenders.state(30, 8, hog::SenderStatus::Enum::Closed);
  EXPECT_FALSE(hog::senderWasClosed(twoSenders.senders, twoSenders.states, 0));
  EXPECT_TRUE(hog::senderWasClosed(twoSenders.senders, twoSenders.states, 1));
}

TEST(Hog, RecoveriesOfOneQueueOrDirectoryTakeTurns) {
  // (a producer that registers its queue again after its reader has ended
  // gets a second session on that queue, and sessions of a hog from before
  // could share a directory)
  using Rounds = std::vector<std::vector<size_t>>;
  EXPECT_TRUE(hog::recoveryRounds({}).empty());

  // as before: all at once, but for a sender that waited for those before it
  EXPECT_TRUE(hog::recoveryRounds({{"/a", "a/1/", false}, {"/b", "b/1/", false}, {"/c", "c/1/", false}}) == Rounds({{0, 1, 2}}));
  EXPECT_TRUE(hog::recoveryRounds({{"/a", "a/1/", true}, {"/b", "b/1/", false}, {"/c", "c/1/", true}, {"/d", "d/1/", false}}) == Rounds({{0, 1}, {2, 3}}));

  // one queue, or one directory, is not read for twice at a time
  EXPECT_TRUE(hog::recoveryRounds({{"/a", "a/1/", false}, {"/b", "b/1/", false}, {"/a", "a/2/", false}, {"/c", "c/1/", false}}) == Rounds({{0, 1}, {2, 3}}));
  EXPECT_TRUE(hog::recoveryRounds({{"/a", "a/1/", false}, {"/b", "a/1/", false}, {"/c", "a/1/", false}}) == Rounds({{0}, {1}, {2}}));
  // (what was started two rounds ago is done)
  EXPECT_TRUE(hog::recoveryRounds({{"/a", "a/1/", false}, {"/a", "a/2/", false}, {"/b", "a/1/", false}}) == Rounds({{0}, {1, 2}}));
}

namespace {

// How many descriptors this process has open on files in the file system that
// 'dir' is in, which is where a session writes its files.
// (A test producer's queue is shared memory, which is somewhere else, and is
//  never closed.)
//
// This counts every such file, whoever opened it, so a test that compares two
// of these counts fails if something else in the process opens a file there in
// between. Threads are not counted by anything here: a session's sender is
// taken to have ended when the session, which it keeps, is gone.
size_t openFilesBeside(const std::string& dir) {
  struct stat where;
  if (::stat(dir.c_str(), &where) != 0) {
    throw std::runtime_error("no directory " + dir);
  }
  struct rlimit lim;
  long maxfd = 65536;
  if (::getrlimit(RLIMIT_NOFILE, &lim) == 0 && lim.rlim_cur != RLIM_INFINITY && lim.rlim_cur < 65536) {
    maxfd = static_cast<long>(lim.rlim_cur);
  }
  size_t n = 0;
  for (long fd = 0; fd < maxfd; ++fd) {
    struct stat sb;
    if (::fstat(static_cast<int>(fd), &sb) == 0 && S_ISREG(sb.st_mode) && sb.st_dev == where.st_dev) {
      ++n;
    }
  }
  return n;
}

// wait for 'f' to be true, for much longer than it should take
bool eventually(const std::function<bool()>& f) {
  const auto deadline = std::chrono::steady_clock::now() + std::chrono::minutes(1);
  while (!f()) {
    if (std::chrono::steady_clock::now() > deadline) {
      return false;
    }
    std::this_thread::sleep_for(std::chrono::milliseconds(10));
  }
  return true;
}

// Wait for there to be no batchsend sessions.
// (The tests before these wait for a sender to close its connection, which it
//  does a little before it ends and lets go of its session. None of them
//  leaves a sender that can't end: each has a destination that takes whatever
//  it is sent.)
bool noBatchSendSessions() {
  return eventually([]() { return hog::batchSendSessions() == 0; });
}

// read the queue of a producer that logs 'n' values and disconnects, as a
// batchsend session in 'dir', until its reader has ended
void runBatchSendSession(const std::string& dir, int n, const std::shared_ptr<std::atomic<int>>& finalized) {
  TestProducer p("hogtsend", hobbes::ty::prim("int"));
  auto mode = batchSendMode();
  mode.batchsendtime = 20000; // (20ms, which is also how soon the reader finds that its producer is gone)
  TestReader r(p, [&](const hobbes::storage::QueueConnection& qc, std::atomic<bool>& conn) {
    hog::pushLocalData(qc, 0, p.group, dir, dir, p.id, hobbes::storage::Platform, mode, conn, [finalized]() { ++*finalized; });
  });
  EXPECT_TRUE(p.log(n));
  r.disconnect();
}

// the segment files that a session in 'dir' has still to send, in order
std::vector<std::string> unsentSegments(const std::string& dir) {
  std::vector<std::string> result;
  for (const auto& e : std::filesystem::directory_iterator(dir + "/test:1")) {
    if (e.path().filename().string().find("segment-") != std::string::npos) {
      result.push_back(e.path().string());
    }
  }
  std::sort(result.begin(), result.end());
  return result;
}

// the files that a session in 'dir' has for what it is reading, or put aside
std::vector<std::string> currentFiles(const std::string& dir) {
  std::vector<std::string> result;
  for (const auto& e : std::filesystem::directory_iterator(dir)) {
    if (e.path().filename().string().find(".current.") == 0) {
      result.push_back(e.path().filename().string());
    }
  }
  return result;
}

}

TEST(Hog, EndedBatchSendSessionsHoldNothing) {
  // Every session that hog had read was kept for as long as hog ran, with the
  // file that it wrote last still open and its sender's thread, so a hog that
  // had served enough queues could not open a file for the next one.
  TempDir tmpDir("/tmp/hobbes-hog-ended-XXXXXX");
  TestDestination dest;
  auto finalized = std::make_shared<std::atomic<int>>(0);
  EXPECT_TRUE(noBatchSendSessions());

  // (the first session opens what the process keeps, like its stat file)
  runBatchSendSession(tmpDir.str() + "/first", 10, finalized);
  EXPECT_TRUE(noBatchSendSessions());
  const size_t files0 = openFilesBeside(tmpDir.str());
  std::vector<int> sent = valuesUpTo(10);

  // (some of these have read nothing when they end, and nothing since the last file that they published)
  // (each takes a second: that is how often a sender looks for the init message that its reader writes)
  const int count = 10;
  std::vector<std::string> dirs;
  for (int i = 0; i < count; ++i) {
    const int n = (i % 4 == 3) ? 0 : 10 + i;
    dirs.push_back(tmpDir.str() + "/s" + std::to_string(i));
    runBatchSendSession(dirs.back(), n, finalized);
    const auto xs = valuesUpTo(n);
    sent.insert(sent.end(), xs.begin(), xs.end());

    // its reader is gone, and with it the file that it was writing
    EXPECT_TRUE(currentFiles(dirs.back()).empty());

    // (a sender that starts while another has files to send looks again 10 seconds later)
    EXPECT_TRUE(noBatchSendSessions());
  }

  EXPECT_TRUE(openFilesBeside(tmpDir.str()) <= files0);
  EXPECT_EQ(finalized->load(), count + 1);

  // everything was sent, once, and in the order of the sessions
  EXPECT_EQ(dest.badFiles.load(), 0);
  {
    std::lock_guard<std::mutex> lk(dest.m);
    EXPECT_TRUE(dest.received == sent);
  }
  for (const auto& dir : dirs) {
    EXPECT_TRUE(unsentSegments(dir).empty());
  }

  // and a hog that reads such a session again, as it does if the one before
  // was killed, finds nothing there to send or to put aside
  for (const int i : {0, 3}) {
    TestDestination again;
    EXPECT_TRUE(recoverBatchSendSession(dirs[i], &again));
    EXPECT_TRUE(noBatchSendSessions());
    EXPECT_TRUE(again.received.empty());
    EXPECT_TRUE(currentFiles(dirs[i]).empty());
  }
  EXPECT_TRUE(openFilesBeside(tmpDir.str()) <= files0);
}

TEST(Hog, BatchSendSessionThatEndsWithItsDestinationDownKeepsItsFiles) {
  // Sessions whose readers have ended are kept while they have files to send,
  // but not the files that their readers were writing
  TempDir tmpDir("/tmp/hobbes-hog-down-XXXXXX");
  TestDestination dest;
  auto down = std::make_shared<std::atomic<bool>>(false);
  hog::setNetConnectionFactory([&dest, down](const std::string& hostport) -> std::unique_ptr<hog::NetConnection> {
    if (*down) {
      throw std::runtime_error("the test destination is down");
    }
    return std::make_unique<TestDestination::Connection>(&dest, hostport);
  });
  auto finalized = std::make_shared<std::atomic<int>>(0);
  EXPECT_TRUE(noBatchSendSessions());

  // (the first session opens what the process keeps, like its stat file)
  runBatchSendSession(tmpDir.str() + "/first", 10, finalized);
  EXPECT_TRUE(noBatchSendSessions());
  const size_t files0 = openFilesBeside(tmpDir.str());

  *down = true;
  const std::vector<std::string> dirs = {tmpDir.str() + "/kept", tmpDir.str() + "/next"};
  const int n = 30;
  for (const auto& dir : dirs) {
    runBatchSendSession(dir, n, finalized);
  }

  // what they read is in the files to send, and nowhere else
  EXPECT_EQ(hog::batchSendSessions(), dirs.size());
  EXPECT_TRUE(openFilesBeside(tmpDir.str()) <= files0);
  auto sent = valuesUpTo(10);
  for (const auto& dir : dirs) {
    EXPECT_TRUE(currentFiles(dir).empty());
    EXPECT_TRUE(std::filesystem::exists(dir + "/test:1/init.gz"));
    std::vector<int> kept;
    for (const auto& path : unsentSegments(dir)) {
      const auto xs = segmentFileValues(path);
      kept.insert(kept.end(), xs.begin(), xs.end());
    }
    EXPECT_TRUE(kept == valuesUpTo(n));
    sent.insert(sent.end(), kept.begin(), kept.end());
  }
  EXPECT_EQ(finalized->load(), 1);

  // and is sent when the destination is back, the first session's before the
  // second's (a sender looks every 10 seconds for what it is waiting for)
  *down = false;
  EXPECT_TRUE(noBatchSendSessions());
  EXPECT_EQ(finalized->load(), 3);
  EXPECT_EQ(dest.badFiles.load(), 0);
  {
    std::lock_guard<std::mutex> lk(dest.m);
    EXPECT_TRUE(dest.received == sent);
  }
  for (const auto& dir : dirs) {
    EXPECT_TRUE(unsentSegments(dir).empty());
  }
  EXPECT_TRUE(openFilesBeside(tmpDir.str()) <= files0);
}

TEST(Hog, BatchSendSessionThatFailsWithNothingReadLeavesNoCurrentFile) {
  // A reader that fails closes the file that it was writing. If nothing was
  // in it, that left a file of no transactions, which a hog that read the
  // session again put aside as one that it couldn't read.
  TempDir tmpDir("/tmp/hobbes-hog-failed-XXXXXX");
  auto finalized = std::make_shared<std::atomic<int>>(0);
  EXPECT_TRUE(noBatchSendSessions());
  {
    TestDestination dest;
    TestProducer p("hogtsend", hobbes::ty::prim("int"));
    const auto mode = batchSendMode();
    std::atomic<bool> threw{false};
    TestReader r(p, [&](const hobbes::storage::QueueConnection& qc, std::atomic<bool>& conn) {
      try {
        hog::pushLocalData(qc, 0, p.group, tmpDir.str(), tmpDir.str(), p.id, hobbes::storage::Platform, mode, conn, [finalized]() { ++*finalized; });
      } catch (const std::exception&) {
        threw = true;
        throw;
      }
    });
    EXPECT_TRUE(p.logCorruptPage());
    EXPECT_TRUE(p.log(20 * TestProducer::queueSize));
    r.disconnect();

    EXPECT_TRUE(threw.load());
    EXPECT_TRUE(noBatchSendSessions());
    EXPECT_TRUE(std::filesystem::exists(tmpDir.str() + "/test:1/init.gz"));
    EXPECT_TRUE(currentFiles(tmpDir.str()).empty());
    EXPECT_TRUE(dest.received.empty());
    EXPECT_EQ(finalized->load(), 0);
  }

  TestDestination again;
  EXPECT_TRUE(recoverBatchSendSession(tmpDir.str(), &again));
  EXPECT_TRUE(noBatchSendSessions());
  EXPECT_TRUE(again.received.empty());
  EXPECT_TRUE(currentFiles(tmpDir.str()).empty());
}

TEST(Hog, RecoveredBatchSendSessionWithNoCurrentFileSendsItsSegmentsOnce) {
  // A reader that ends leaves its last transactions in a segment, and no
  // current file. This is what a hog finds that reads the session again after
  // one was killed then, before that segment was sent.
  // (The directory is made by hand. Nothing here stops a session between the
  //  steps that it takes to publish a file.)
  TempDir tmpDir("/tmp/hobbes-hog-nocurrent-XXXXXX");
  const std::string destDir = tmpDir.str() + "/test:1";
  EXPECT_TRUE(std::filesystem::create_directory(destDir));
  std::ofstream(destDir + "/init.gz") << "init";
  makeSegment(destDir + "/segment-0000000003.gz", 0, 10);
  makeSegment(destDir + "/segment-0000000004.gz", 10, 20);
  EXPECT_TRUE(noBatchSendSessions());

  for (const int left : {20, 0}) {
    TestDestination dest;
    EXPECT_TRUE(recoverBatchSendSession(tmpDir.str(), &dest));
    EXPECT_TRUE(noBatchSendSessions());
    EXPECT_TRUE(dest.received == valuesUpTo(left));
    EXPECT_TRUE(currentFiles(tmpDir.str()).empty());
    EXPECT_TRUE(unsentSegments(tmpDir.str()).empty());
  }
}

namespace {

using SessionGroupPtr = std::unique_ptr<hog::SessionGroup, void (*)(hog::SessionGroup*)>;

SessionGroupPtr newSessionGroup(bool consolidate, hobbes::StoredSeries::StorageMode sm = hobbes::StoredSeries::Raw) {
  return SessionGroupPtr(hog::makeSessionGroup(consolidate, sm), &hog::destroySessionGroup);
}

hobbes::storage::statement statementOf(const std::string& name, uint32_t id, const hobbes::MonoTypePtr& type) {
  hobbes::storage::statement s;
  s.name  = name;
  s.flags = 0;
  s.line  = 0;
  s.id    = id;
  hobbes::encode(type, &s.type);
  return s;
}

hog::ProcessTxnF openSession(const SessionGroupPtr& sg, const std::string& dir, const hobbes::storage::statements& stmts, hobbes::storage::CommitMethod cm = hobbes::storage::AutoCommit) {
  return hog::appendStorageSession(sg.get(), dir, hobbes::storage::Reliable, cm, stmts);
}

// what a producer sends to open a session in group 'g' and store 'txns' in it
std::vector<uint8_t> producerStream(const hobbes::storage::statements& stmts, const std::vector<std::vector<uint8_t>>& txns = {{}}) {
  std::vector<uint8_t> r;
  appendFrame(&r, std::vector<uint8_t>{'g'});

  std::vector<uint8_t> init;
  appendValue(&init, static_cast<uint32_t>(hobbes::storage::Reliable));
  appendValue(&init, static_cast<uint32_t>(hobbes::storage::AutoCommit));
  appendValue(&init, stmts.size());
  for (const auto& s : stmts) {
    appendSized(&init, s.name);
    appendValue(&init, s.flags);
    appendSized(&init, s.fmtstr);
    appendSized(&init, s.file);
    appendValue(&init, s.line);
    appendValue(&init, s.id);
    appendSized(&init, s.type);
  }
  appendFrame(&r, zlibCompress(init));

  std::vector<uint8_t> data;
  for (const auto& t : txns) {
    appendSized(&data, t);
  }
  appendFrame(&r, zlibCompress(data));
  return r;
}

// the same, counting the acknowledgements that hog sends back
class AckCountingConnection : public BufferConnection {
public:
  AckCountingConnection(std::vector<uint8_t> data, size_t* acks) : BufferConnection(std::move(data)), acks(acks) {}
  bool send(const void*, size_t) override { ++*this->acks; return true; }
private:
  size_t* acks;
};

size_t acksFor(const SessionGroupPtr& sg, const std::string& dir, const hobbes::storage::statements& stmts, uint64_t maxSessionCost = hog::defaultMaxSessionCost) {
  size_t acks = 0;
  hog::runRecvConnection(sg.get(), std::make_unique<AckCountingConnection>(producerStream(stmts), &acks), dir + "/$GROUP/", hog::defaultMaxSegmentBytes, maxSessionCost);
  return acks;
}

// the acknowledgements hog sends a producer for the frames in 'stream'
size_t acksForStream(const std::string& dir, std::vector<uint8_t> stream) {
  auto   sessions = newSessionGroup(false);
  size_t acks     = 0;
  hog::runRecvConnection(sessions.get(), std::make_unique<AckCountingConnection>(std::move(stream), &acks), dir + "/$GROUP/");
  return acks;
}

// how many more of them it sends when one more frame, 'segment', follows a
// session's opening: one if the segment is taken, and none if it is not
size_t acksForSegment(const std::string& dir, const hobbes::storage::statements& stmts, const std::vector<uint8_t>& segment) {
  const std::vector<uint8_t> opening = producerStream(stmts);
  std::vector<uint8_t> stream = opening;
  appendFrame(&stream, segment);
  return acksForStream(dir, stream) - acksForStream(dir, opening);
}

size_t logFilesIn(const std::string& dir) {
  size_t n = 0;
  for (const auto& e : std::filesystem::recursive_directory_iterator(dir)) {
    if (e.path().extension() == ".log") { ++n; }
  }
  return n;
}

hobbes::MonoTypePtr recordOf(size_t n, const std::string& field, const hobbes::MonoTypePtr& t) {
  hobbes::Record::Members ms;
  for (size_t i = 0; i < n; ++i) {
    ms.push_back(hobbes::Record::Member(field + hobbes::str::from(i), t));
  }
  return hobbes::MonoTypePtr(hobbes::Record::make(ms));
}

hobbes::MonoTypePtr enumOf(size_t n) {
  hobbes::Variant::Members ms;
  for (size_t i = 0; i < n; ++i) {
    ms.push_back(hobbes::Variant::Member("c" + hobbes::str::from(i), hobbes::primty("unit"), static_cast<unsigned int>(i)));
  }
  return hobbes::MonoTypePtr(hobbes::Variant::make(ms));
}

hobbes::MonoTypePtr nestedArrays(size_t n, hobbes::MonoTypePtr t) {
  for (size_t i = 0; i < n; ++i) {
    t = hobbes::arrayty(t);
  }
  return t;
}

uint64_t costOf(const hobbes::MonoTypePtr& t, bool compressed = false) {
  hog::CompileCost c(std::numeric_limits<uint64_t>::max(), compressed);
  c.addDescription("s", 0);
  c.addStatement("s", t);
  return c.units();
}

}

TEST(Hog, ARefusedSessionLetsGoOfItsTypes) {
  // Types are entered in a process-wide memo, which holds on to them until it
  // is compacted, and hog's compiler remembers what it has been asked about
  // types as well. A collector outlives any number of sessions it refuses.
  //
  // Nothing can be stored as a type-level string, which is found out when a
  // storage type is looked for.
  size_t made = 0;
  std::weak_ptr<hobbes::MonoType> held;
  auto unstorable = [&](const std::string& name, uint32_t id) {
    const hobbes::MonoTypePtr t(hobbes::TString::make("a type in refused session " + hobbes::str::from(++made)));
    held = t;
    return hobbes::storage::statements{statementOf(name, id, hobbes::MonoTypePtr(hobbes::Record::make({
      hobbes::Record::Member("a", hobbes::primty("int")),
      hobbes::Record::Member("b", t)
    })))};
  };

  for (bool consolidate : {false, true}) {
    TempDir tmpDir("/tmp/hobbes-hog-refused-XXXXXX");
    auto sessions = newSessionGroup(consolidate);

    // as it is read off the wire, refused there or not (it is read again later)
    auto stmts = unstorable("S", 0);
    EXPECT_TRUE(!held.expired()); // (the memo has it)
    EXPECT_EQ(acksFor(sessions, tmpDir.str(), stmts, 1), size_t{0});
    EXPECT_TRUE(held.expired());

    stmts = unstorable("S", 0);
    EXPECT_EQ(acksFor(sessions, tmpDir.str(), stmts), size_t{0});
    EXPECT_TRUE(held.expired());

    // before anything is prepared for it, and while it is
    stmts = unstorable("S", 7);
    EXPECT_EXCEPTION_MSG(openSession(sessions, tmpDir.str() + "/", stmts), std::runtime_error, "out of range");
    EXPECT_TRUE(held.expired());

    stmts = unstorable("S", 0);
    EXPECT_EXCEPTION_MSG(openSession(sessions, tmpDir.str() + "/", stmts), std::runtime_error, "Cannot determine storage type");
    EXPECT_TRUE(held.expired());

    // and with a statement before it that can be stored (what is generated to
    // store that one stays, as it does for a session that is accepted)
    stmts = unstorable("T", 1);
    stmts.insert(stmts.begin(), statementOf("S", 0, hobbes::primty("int")));
    EXPECT_EXCEPTION_MSG(openSession(sessions, tmpDir.str() + "/", stmts), std::runtime_error, "Cannot determine storage type");
    EXPECT_TRUE(held.expired());

    EXPECT_EQ(logFilesIn(tmpDir.str()), size_t{0});
  }
}

TEST(Hog, AnArrayOfElementsWithNoDataIsRefused) {
  // what limits an array's length is the bytes that have to be there for its
  // elements, and these take none
  using namespace hobbes;
  const MonoTypePtr unit = primty("unit"), i = primty("int");
  const MonoTypePtr units = tuplety(list(unit, unit)), alias = primty("u", unit);
  auto sa = [](const MonoTypePtr& t, long n) { return MonoTypePtr(FixedArray::make(t, MonoTypePtr(TLong::make(n)))); };
  auto accepted = [](const MonoTypePtr& t) {
    try {
      hog::checkWireType("s", t);
      return true;
    } catch (const std::runtime_error& ex) {
      EXPECT_TRUE(std::string(ex.what()).find("elements that have no data") != std::string::npos);
      return false;
    }
  };

  for (const auto& nothing : {unit, units, alias, primty("v", units), sa(unit, 3), sa(i, 0), tuplety(list(alias, sa(i, 0)))}) {
    EXPECT_TRUE(!accepted(arrayty(nothing)));
    EXPECT_TRUE(!accepted(arrayty(arrayty(nothing))));
    EXPECT_TRUE(!accepted(sa(nothing, 1L << 62)));
    EXPECT_TRUE(!accepted(tuplety(list(i, sa(sa(nothing, 2), 2)))));
    EXPECT_TRUE(!accepted(primty("w", arrayty(nothing))));
    EXPECT_TRUE(!accepted(tapp(primty("carray", tabs(str::strings("t"), tuplety(list(primty("long"), arrayty(tvar("t")))))), list(nothing))));
  }
  for (const auto& some : {i, tuplety(list(i, unit)), arrayty(i), enumOf(2), sa(i, 3), primty("n", i)}) {
    EXPECT_TRUE(accepted(some));
    EXPECT_TRUE(accepted(arrayty(some)));
    EXPECT_TRUE(accepted(sa(some, 3)));
    EXPECT_TRUE(accepted(tuplety(list(unit, units, sa(some, 0)))));
  }

  // (not from a producer on this host, whose reader would end hog for it)
  TempDir tmpDir("/tmp/hobbes-hog-nothing-XXXXXX");
  auto sessions = newSessionGroup(false);
  const storage::statements stmts = {statementOf("S", 0, arrayty(arrayty(unit)))};
  EXPECT_EQ(acksFor(sessions, tmpDir.str(), stmts), size_t{0});
  EXPECT_EQ(logFilesIn(tmpDir.str()), size_t{0});
  openSession(sessions, tmpDir.str() + "/", stmts);
  EXPECT_EQ(logFilesIn(tmpDir.str()), size_t{1});
}

TEST(Hog, TypesOfNoSizeCanBeStored) {
  // (these compiled to LLVM code that wasn't valid, which could end hog)
  using namespace hobbes;
  const MonoTypePtr unit = primty("unit"), units = tuplety(list(unit, unit));
  const MonoTypePtr none = FixedArray::make(primty("int"), MonoTypePtr(TLong::make(0)));
  TempDir tmpDir("/tmp/hobbes-hog-nosize-XXXXXX");
  auto sessions = newSessionGroup(false);

  Variant::Members ms;
  ms.push_back(Variant::Member("a", arrayty(primty("char")), 0));
  ms.push_back(Variant::Member("b", units, 1));
  size_t n = 0;
  for (const auto& t : {primty("int"), units, none, MonoTypePtr(FixedArray::make(arrayty(primty("char")), MonoTypePtr(TLong::make(0)))), MonoTypePtr(Variant::make(ms))}) {
    EXPECT_EQ(acksFor(sessions, tmpDir.str(), {statementOf("s" + str::from(n++), 0, t)}), size_t{2});
  }
}

TEST(Hog, WhatIsMadeForAValueIsCheckedFirst) {
  const std::vector<uint8_t> data(1000);
  hobbes::storage::Transaction txn(data.data(), data.size());
  const long past = static_cast<long>(hog::maxMemoryPastWire), most = std::numeric_limits<long>::max();

  // nothing is limited for a producer on this host
  EXPECT_TRUE(hog::hstoreCanMake(txn, 1, 1L << 30));
  EXPECT_FALSE(hog::hstoreCanMake(txn, 1, -1));
  hog::DecodeLimit anySize(1UL << 62);

  // the bytes it must have are there (or it's small enough not to say)
  EXPECT_TRUE(hog::hstoreCanMake(txn, 0, past));
  EXPECT_TRUE(hog::hstoreCanMake(txn, 1, 0));
  EXPECT_TRUE(hog::hstoreCanMake(txn, 1000, past));
  EXPECT_TRUE(hog::hstoreCanMake(txn, 1, past + 16 * 1000));
  EXPECT_FALSE(hog::hstoreCanMake(txn, 1, past + 16 * 1001));
  EXPECT_TRUE(hog::hstoreCanMake(txn, 10, past + 16 * 100));
  EXPECT_FALSE(hog::hstoreCanMake(txn, 10, past + 16 * 101));
  for (long n : {-1L, most, most / 2, (1L << 61) + 1}) {
    EXPECT_FALSE(hog::hstoreCanMake(txn, n, past + 160));
    EXPECT_FALSE(hog::hstoreCanMake(txn, 1, n));
  }

  // and it's within the limit, with what there is already
  hobbes::resetMemoryPool();
  {
    hog::DecodeLimit limit(1024 * 1024);
    EXPECT_TRUE(hog::hstoreCanMake(txn, 16, past));
    EXPECT_FALSE(hog::hstoreCanMake(txn, 17, past));
    hobbes::memalloc(past, 8);
    EXPECT_TRUE(hog::hstoreCanMake(txn, 15, past));
    EXPECT_FALSE(hog::hstoreCanMake(txn, 16, past));
    hobbes::resetMemoryPool();
    EXPECT_TRUE(hog::hstoreCanMake(txn, 16, past));
  }
  EXPECT_TRUE(hog::hstoreCanMake(txn, 17, past));
}

TEST(Hog, TypesOfValuesFarLargerThanTheirDataAreRefused) {
  using namespace hobbes;
  auto bytes = [](long n) { return MonoTypePtr(FixedArray::make(primty("byte"), MonoTypePtr(TLong::make(n)))); };
  auto either = [](const MonoTypePtr& a, const MonoTypePtr& b) {
    return MonoTypePtr(Variant::make({Variant::Member("a", a, 0), Variant::Member("b", b, 1)}));
  };
  auto accepted = [](const MonoTypePtr& t) {
    try {
      hog::checkWireType("s", t);
      return true;
    } catch (const std::runtime_error& ex) {
      EXPECT_TRUE(std::string(ex.what()).find("far more memory") != std::string::npos);
      return false;
    }
  };
  const long large = 1024 * 1024;
  const MonoTypePtr unit = primty("unit"), i = primty("int");
  const MonoTypePtr padded = Record::make({Record::Member("x", primty("byte")), Record::Member("y", primty("long"))});

  for (const auto& t : {either(unit, bytes(large)), either(bytes(100), either(unit, bytes(large)))}) {
    EXPECT_FALSE(accepted(t));
    EXPECT_FALSE(accepted(arrayty(t)));
    EXPECT_FALSE(accepted(primty("named", arrayty(tuplety(list(i, t))))));
    EXPECT_FALSE(accepted(either(i, arrayty(t))));
  }
  for (const auto& t : {bytes(large), either(bytes(large), bytes(large + 1)), either(unit, bytes(60000)), tuplety(list(i, bytes(large))),
                        MonoTypePtr(FixedArray::make(padded, MonoTypePtr(TLong::make(large)))), MonoTypePtr(FixedArray::make(either(unit, primty("long")), MonoTypePtr(TLong::make(large))))}) {
    EXPECT_TRUE(accepted(t));
    EXPECT_TRUE(accepted(arrayty(t)));
  }
}

namespace {
// how many entries 'log' has
size_t logEntriesIn(const std::string& dir) {
  for (const auto& e : std::filesystem::recursive_directory_iterator(dir)) {
    if (e.path().extension() == ".log") {
      hobbes::cc c;
      c.define("f", "inputFile :: (LoadFile \"" + e.path().string() + "\" w) => w");
      return static_cast<size_t>(c.compileFn<long()>("size(f.log[:0])")());
    }
  }
  return 0;
}

// the sizes of the [|a:(), b:[:byte|60000:]|] stored as 'S', and how many entries 'log' has
std::pair<std::string, size_t> storedArrays(const std::string& dir) {
  for (const auto& e : std::filesystem::recursive_directory_iterator(dir)) {
    if (e.path().extension() == ".log") {
      hobbes::cc c;
      c.define("f", "inputFile :: (LoadFile \"" + e.path().string() + "\" w) => w");
      return std::make_pair(
        hobbes::makeStdString(c.compileFn<const hobbes::array<char>*()>("show([size(x)|x<-f.S][:0])")()),
        static_cast<size_t>(c.compileFn<long()>("size(f.log[:0])")())
      );
    }
  }
  return std::make_pair(std::string("no file"), size_t{0});
}
}

TEST(Hog, AValueThatCantBeReadEndsItsTransactionOnly) {
  // an element of this array is 4 bytes on the wire, and 60KB in memory
  using namespace hobbes;
  const MonoTypePtr t = Variant::make({Variant::Member("a", primty("unit"), 0), Variant::Member("b", FixedArray::make(primty("byte"), MonoTypePtr(TLong::make(60000))), 1)});
  const storage::statements stmts = {statementOf("S", 0, arrayty(t))};

  auto statementWith = [](size_t claimed, size_t sent) {
    std::vector<uint8_t> r;
    appendValue(&r, uint32_t{0});
    appendValue(&r, uint64_t{claimed});
    r.resize(r.size() + 4 * sent);
    return r;
  };
  auto join = [](std::vector<uint8_t> a, const std::vector<uint8_t>& b) { a.insert(a.end(), b.begin(), b.end()); return a; };

  EXPECT_EQ(hog::maxDecodedBytes(1024 * 1024), uint64_t{256 * 1024 * 1024});
  EXPECT_EQ(hog::maxDecodedBytes(hog::defaultMaxSegmentBytes), hog::defaultMaxSegmentBytes);

  std::vector<uint8_t> many;
  for (size_t i = 0; i < 100; ++i) { many = join(many, statementWith(1, 1)); }
  const std::vector<std::vector<uint8_t>> txns = {
    statementWith(3, 3),
    join(statementWith(5000, 5000), statementWith(6, 6)),  // too large
    join(statementWith(2, 2), statementWith(9, 1)),        // cut short
    statementWith(4, 4)
  };

  TempDir tmpDir("/tmp/hobbes-hog-decoded-XXXXXX");
  for (bool consolidate : {false, true}) {
    auto sessions = newSessionGroup(consolidate);
    size_t acks = 0;
    const std::string dir = tmpDir.str() + (consolidate ? "/c" : "/s");
    hog::runRecvConnection(sessions.get(), std::make_unique<AckCountingConnection>(producerStream(stmts, txns), &acks), dir + "/$GROUP/", 1024 * 1024);
    EXPECT_EQ(acks, size_t{2});
    const auto stored = storedArrays(dir);
    EXPECT_EQ(stored.first, "[3, 2, 4]");
    EXPECT_EQ(stored.second, size_t{3});
  }

  // reading the elements of an array takes memory too, also where its length is fixed
  {
    const MonoTypePtr elem = Variant::make({Variant::Member("a", primty("unit"), 0), Variant::Member("b", primty("long"), 1)});
    const storage::statements fixed = {statementOf("S", 0, MonoTypePtr(FixedArray::make(elem, MonoTypePtr(TLong::make(5000)))))};
    std::vector<uint8_t> one(4 + 5000 * 4);
    for (bool fits : {false, true}) {
      auto sessions = newSessionGroup(false);
      const std::string dir = tmpDir.str() + (fits ? "/f1" : "/f0");
      auto store = openSession(sessions, dir + "/", fixed);
      // (it takes 80KB, and reading it several times that)
      hog::DecodeLimit limit(fits ? 1024 * 1024 : 180 * 1024);
      storage::Transaction txn(one.data(), one.size());
      store(txn);
      EXPECT_EQ(logEntriesIn(dir), size_t{fits ? 1u : 0u});
    }
  }

  // the limit is for each statement, not for all that a transaction has
  {
    auto sessions = newSessionGroup(false);
    auto store = openSession(sessions, tmpDir.str() + "/m/", stmts);
    hog::DecodeLimit limit(1024 * 1024);
    storage::Transaction txn(many.data(), many.size());
    store(txn);
  }
  EXPECT_EQ(storedArrays(tmpDir.str() + "/m").second, size_t{100});
}

TEST(Hog, AnUnknownStatementEndsItsTransactionAndIsSaidOnce) {
  // a statement has no length of its own in a transaction, so nothing after one
  // that the session doesn't have can be read: a line used to be printed for it,
  // and for every four bytes after it
  using namespace hobbes;
  const storage::statements ints = {statementOf("x", 0, primty("int"))};
  // (compressed storage takes records only)
  const storage::statements records = {statementOf("x", 0, MonoTypePtr(Record::make({Record::Member("v", primty("int"))})))};

  auto entry = [](uint32_t id, int x) {
    std::vector<uint8_t> r;
    appendValue(&r, id);
    appendValue(&r, x);
    return r;
  };
  auto join = [](std::vector<uint8_t> a, const std::vector<uint8_t>& b) { a.insert(a.end(), b.begin(), b.end()); return a; };

  std::vector<uint8_t> unknownOnly;
  for (size_t i = 0; i < 1000; ++i) { appendValue(&unknownOnly, uint32_t{0xffffffff}); }
  const std::vector<std::vector<uint8_t>> txns = {
    entry(0, 0),
    join(join(entry(0, 1), entry(7, 100)), entry(0, 101)), // what follows statement 7 isn't read
    unknownOnly,
    join(entry(1, 102), entry(0, 103)),
    {0, 0, 0, 0, 9},                                       // a value that is cut short
    join(entry(0, 2), {0, 0, 0, 0, 9, 9}),                 // (and another)
  };

  auto count = [](const std::string& text, const std::string& what) {
    size_t n = 0;
    for (size_t p = 0; (p = text.find(what, p)) != std::string::npos; p += what.size()) { ++n; }
    return n;
  };

  TempDir tmpDir("/tmp/hobbes-hog-unknown-XXXXXX");
  size_t n = 0;
  for (auto sm : {StoredSeries::Raw, StoredSeries::Compressed}) {
    for (auto cm : {storage::AutoCommit, storage::ManualCommit}) {
      const std::string dir = tmpDir.str() + "/" + std::to_string(n++);
      auto sessions = newSessionGroup(false, sm);
      auto store = openSession(sessions, dir + "/", sm == StoredSeries::Raw ? ints : records, cm);

      // (hog writes what it has to say to its standard output)
      std::ostringstream said;
      struct Capture {
        explicit Capture(std::ostream& to) : was(std::cout.rdbuf(to.rdbuf())) { }
        ~Capture() { std::cout.rdbuf(was); }
        Capture(const Capture&) = delete;
        Capture& operator=(const Capture&) = delete;
        std::streambuf* was;
      };
      {
        Capture capture(said);
        for (const auto& txn : txns) {
          storage::Transaction t(txn.data(), txn.size());
          store(t);
        }
      }
      EXPECT_EQ(count(said.str(), "got bad log id #7 "), size_t{1});
      EXPECT_EQ(count(said.str(), "bad log id"), size_t{1});
      // (and so is a value that can't be read)
      EXPECT_EQ(count(said.str(), "couldn't read a value"), size_t{1});
      EXPECT_EQ(count(said.str(), "\n"), size_t{2});

      if (sm == StoredSeries::Raw) {
        EXPECT_TRUE(storedValues(dir) == valuesUpTo(3));
      }
    }
  }
}

TEST(Hog, OnlyWhatWasSentIsStored) {
  // a variant takes the size of its largest constructor, and is stored whole
  using namespace hobbes;
  const MonoTypePtr bytes = FixedArray::make(primty("byte"), MonoTypePtr(TLong::make(64)));
  const MonoTypePtr padded = Record::make({Record::Member("x", primty("byte")), Record::Member("y", primty("long"))});
  auto either = [](const MonoTypePtr& a, const MonoTypePtr& b) {
    Variant::Members ms;
    ms.push_back(Variant::Member("a", a, 0));
    ms.push_back(Variant::Member("b", b, 1));
    return MonoTypePtr(Variant::make(ms));
  };
  // (one with a variant is read field by field, and one with an array is stored that way too)
  const MonoTypePtr withVariant = Record::make({Record::Member("x", primty("byte")), Record::Member("y", primty("long")), Record::Member("z", either(primty("long"), primty("unit")))});
  const MonoTypePtr withArray = Record::make({Record::Member("x", primty("byte")), Record::Member("y", primty("long")), Record::Member("z", arrayty(primty("char")))});
  const storage::statements stmts = {
    statementOf("S0", 0, either(primty("unit"), bytes)),
    statementOf("S1", 1, either(padded, primty("unit"))),
    statementOf("S2", 2, either(withVariant, primty("unit"))),
    statementOf("S3", 3, either(withArray, primty("unit")))
  };

  std::vector<std::vector<uint8_t>> txns(4);
  for (uint32_t i = 0; i < 4; ++i) {
    appendValue(&txns[i], i); // the statement
    appendValue(&txns[i], uint32_t{0}); // constructor 'a'
  }
  for (auto* t : {&txns[1], &txns[2], &txns[3]}) {
    t->push_back(1);
    appendValue(t, uint64_t{2});
  }
  appendValue(&txns[2], uint32_t{0}); // (z's constructor, and its value)
  appendValue(&txns[2], uint64_t{0});
  appendValue(&txns[3], uint64_t{0}); // (z's length)

  // (and the second constructor, where it's the small one)
  for (uint32_t i = 1; i < 4; ++i) {
    std::vector<uint8_t> t;
    appendValue(&t, i);
    appendValue(&t, uint32_t{1});
    txns.push_back(t);
  }

  TempDir tmpDir("/tmp/hobbes-hog-stale-XXXXXX");
  auto sessions = newSessionGroup(false);
  for (auto cm : {storage::AutoCommit, storage::ManualCommit}) {
    auto store = openSession(sessions, tmpDir.str() + "/", stmts, cm);
    for (const auto& txn : txns) {
      // leave something to find in the memory that values are read into
      resetMemoryPool();
      memset(memalloc(16384, 8), 0xa5, 16384);
      resetMemoryPool();
      hobbes::storage::Transaction t(txn.data(), txn.size());
      store(t);
    }
  }

  size_t found = 0;
  for (const auto& e : std::filesystem::directory_iterator(tmpDir.str())) {
    std::ifstream f(e.path(), std::ios::binary);
    const std::string content((std::istreambuf_iterator<char>(f)), std::istreambuf_iterator<char>());
    EXPECT_TRUE(!content.empty());
    for (size_t p = 0; (p = content.find("\xa5\xa5\xa5", p)) != std::string::npos; p += 3) { ++found; }
  }
  EXPECT_EQ(found, size_t{0});
}

TEST(Hog, ASessionThatWouldTakeTooLongToPrepareIsRefused) {
  TempDir tmpDir("/tmp/hobbes-hog-cost-XXXXXX");
  auto sessions = newSessionGroup(false);
  const auto intT = hobbes::primty("int");

  // refused before it is acknowledged, whatever makes it expensive
  EXPECT_EQ(acksFor(sessions, tmpDir.str(), {statementOf("S", 0, nestedArrays(1000, intT))}), size_t{0});
  EXPECT_EQ(acksFor(sessions, tmpDir.str(), {statementOf("S", 0, recordOf(5000, "f", intT))}), size_t{0});
  EXPECT_EQ(acksFor(sessions, tmpDir.str(), {statementOf("S", 0, enumOf(5000))}), size_t{0});

  hobbes::storage::statements many;
  for (uint32_t i = 0; i < 10000; ++i) {
    many.push_back(statementOf("s" + hobbes::str::from(i), i, intT));
  }
  EXPECT_EQ(acksFor(sessions, tmpDir.str(), many), size_t{0});
  EXPECT_EQ(logFilesIn(tmpDir.str()), size_t{0});

  // the limit is the collector's to set (once for the session, once for the data)
  const hobbes::storage::statements small = {statementOf("S", 0, recordOf(8, "f", intT))};
  EXPECT_EQ(acksFor(sessions, tmpDir.str(), small, 5), size_t{0});
  EXPECT_EQ(acksFor(sessions, tmpDir.str(), small, 50), size_t{2});
  EXPECT_EQ(logFilesIn(tmpDir.str()), size_t{1});
}

TEST(Hog, TheCostOfATypeIsThatOfItsDistinctParts) {
  const auto doubleT = hobbes::primty("double");
  const auto r30     = recordOf(30, "f", doubleT);

  // a struct logged nine times over is compiled once
  EXPECT_TRUE(costOf(recordOf(9, "a", r30)) < costOf(r30) + 20);
  EXPECT_TRUE(costOf(recordOf(9, "a", r30)) < 100);

  // width and depth count for more than in proportion, an enum for less
  EXPECT_TRUE(costOf(recordOf(1000, "f", doubleT)) > 10 * costOf(recordOf(125, "f", doubleT)));
  EXPECT_TRUE(costOf(nestedArrays(800, doubleT)) > 10 * costOf(nestedArrays(100, doubleT)));
  EXPECT_TRUE(costOf(enumOf(500)) < costOf(recordOf(500, "f", doubleT)));

  // a type function makes a type of its own for each thing it is applied to,
  // and is written down once
  const hobbes::MonoTypePtr x = hobbes::tvar("x");
  hobbes::Record::Members ms;
  for (size_t i = 0; i < 100; ++i) {
    ms.push_back(hobbes::Record::Member("f" + hobbes::str::from(i), x));
  }
  const auto f = hobbes::primty("wide", hobbes::tabs(hobbes::str::strings("x"), hobbes::MonoTypePtr(hobbes::Record::make(ms))));
  const uint64_t one = costOf(hobbes::tapp(f, hobbes::list(doubleT)));
  EXPECT_TRUE(one > 100);

  hobbes::Record::Members as;
  for (long i = 0; i < 10; ++i) {
    as.push_back(hobbes::Record::Member("a" + hobbes::str::from(i), hobbes::tapp(f, hobbes::list(hobbes::carrayty(doubleT, hobbes::tlong(i + 1))))));
  }
  EXPECT_TRUE(costOf(hobbes::MonoTypePtr(hobbes::Record::make(as))) > 9 * one);

  // a thousand statements of ordinary size are within the default limit
  hog::CompileCost c;
  for (size_t i = 0; i < 1000; ++i) {
    c.addDescription("s", 300);
    c.addStatement("s", recordOf(8, "s" + hobbes::str::from(i) + "_", doubleT));
  }
  EXPECT_TRUE(c.units() < hog::defaultMaxSessionCost);

  // and those that all store one struct cost little more than it does
  hog::CompileCost same;
  for (size_t i = 0; i < 1000; ++i) {
    same.addDescription("s", 1000);
    same.addStatement("s", r30);
  }
  EXPECT_TRUE(same.units() < costOf(r30) + 2000);

  // each step through the members copies the names of the rest
  EXPECT_TRUE(costOf(recordOf(100, std::string(4000, 'n'), doubleT)) > 10 * costOf(recordOf(100, "n", doubleT)));
  EXPECT_TRUE(costOf(recordOf(400, std::string(4000, 'n'), doubleT)) > hog::defaultMaxSessionCost);
  EXPECT_TRUE(costOf(recordOf(100, std::string(20, 'n'), doubleT)) < costOf(recordOf(100, "n", doubleT)) + 20);

  // a description that's too long isn't decoded
  hog::CompileCost d;
  EXPECT_EXCEPTION_MSG(d.addDescription("s", 100 * 1024 * 1024), std::runtime_error, "too long to prepare");
}

TEST(Hog, ACompressedSessionIsAlsoChargedForItsModels) {
  // twenty of the same thing at each of three levels: little to compile, but
  // each of the 8,000 int128 at the bottom has models of its own
  using namespace hobbes;
  MonoTypePtr wide = primty("int128");
  for (size_t i = 0; i < 3; ++i) {
    wide = recordOf(20, "f", wide);
  }
  EXPECT_TRUE(costOf(wide) < 200);
  EXPECT_EQ(costOf(wide, true) - costOf(wide), uint64_t{16 * 8000 / 4});

  const MonoTypePtr ordinary = Record::make({Record::Member("id", primty("long")), Record::Member("text", arrayty(primty("char")))});
  EXPECT_EQ(costOf(ordinary, true) - costOf(ordinary), uint64_t{(8 + 8 + 1) / 4});

  // there's still room for a producer with many statements
  hog::CompileCost many(hog::defaultMaxSessionCost, true);
  for (size_t i = 0; i < 600; ++i) {
    many.addDescription("s", 200);
    many.addStatement("s", recordOf(8, "s" + str::from(i) + "_", primty("double")));
  }

  // (the description of this is small, but what it has written out is past any count)
  MonoTypePtr huge = primty("int");
  for (size_t i = 0; i < 100; ++i) {
    huge = recordOf(2, "f", arrayty(huge));
  }
  hog::CompileCost c(std::numeric_limits<uint64_t>::max() / 8, true);
  EXPECT_EXCEPTION_MSG(c.addStatement("s", huge), std::runtime_error, "too long to prepare");

  for (auto sm : {StoredSeries::Raw, StoredSeries::Compressed}) {
    TempDir tmpDir("/tmp/hobbes-hog-models-XXXXXX");
    auto sessions = newSessionGroup(false, sm);
    // (for the raw one, only whether the types are accepted is of interest)
    const auto stmts = storage::statements{statementOf("S", 0, sm == StoredSeries::Compressed ? wide : ordinary)};
    EXPECT_EQ(acksFor(sessions, tmpDir.str(), stmts), size_t{sm == StoredSeries::Compressed ? 0u : 2u});
    EXPECT_EQ(logFilesIn(tmpDir.str()), size_t{sm == StoredSeries::Compressed ? 0u : 1u});
  }
}

TEST(Hog, ACompressedSessionThatCantBeModelledEndsAlone) {
  // these have no compression model, and looking for one didn't end
  using namespace hobbes;
  TempDir tmpDir("/tmp/hobbes-hog-nomodel-XXXXXX");
  auto sessions = newSessionGroup(false, StoredSeries::Compressed);
  const MonoTypePtr unit = primty("unit"), i = primty("int");

  auto field = [](const MonoTypePtr& t) { return MonoTypePtr(Record::make({Record::Member("a", t)})); };
  auto flips = [](const std::string& n, const std::string& x, const std::string& y) {
    return primty(n.c_str(), tabs(list(x, y), tapp(tvar(y), list(tvar(y), tvar(x)))));
  };
  const MonoTypePtr circular = field(arrayty(tapp(flips("p", "a", "b"), list(flips("p", "a", "b"), flips("q", "c", "d"))))); // (in an array, as it has no layout)
  EXPECT_EXCEPTION_MSG(openSession(sessions, tmpDir.str() + "/", {statementOf("s", 0, field(TString::make("x")))}), std::runtime_error, "Cannot determine compression model type");
  EXPECT_EXCEPTION(openSession(sessions, tmpDir.str() + "/", {statementOf("s", 0, circular)}));

  // a producer on the network is refused before one is looked for
  for (const auto& t : {field(TString::make("x")), arrayty(field(field(TLong::make(1)))), circular}) {
    EXPECT_EQ(acksFor(sessions, tmpDir.str(), {statementOf("s", 0, t)}), size_t{0});
  }

  // these do have one, and were taken for types like those
  Variant::Members ms;
  ms.push_back(Variant::Member("c0", i, 0));
  ms.push_back(Variant::Member("c1", unit, 1));
  size_t n = 0;
  for (const auto& t : {Record::make({Record::Member("a", i), Record::Member("b", unit)}), Record::make({Record::Member("a", i), Record::Member("b", FixedArray::make(i, MonoTypePtr(TLong::make(0))))}), field(tuplety(list(i, unit))), field(Variant::make(ms))}) {
    EXPECT_EQ(acksFor(sessions, tmpDir.str(), {statementOf("s" + str::from(n++), 0, MonoTypePtr(t))}), size_t{2});
  }
}

TEST(Hog, SessionCostLimitCanBeSetAtRuntime) {
  const char* unset[] = {"hog", "-s", "1234"};
  EXPECT_EQ(hog::config(3, unset).maxSessionCost, hog::defaultMaxSessionCost);
  const char* set[] = {"hog", "-s", "1234", "--max-session-cost", "123456"};
  EXPECT_EQ(hog::config(5, set).maxSessionCost, uint64_t{123456});
  const char* zero[] = {"hog", "-s", "1234", "--max-session-cost", "0"};
  EXPECT_EXCEPTION_MSG(hog::config(5, zero), std::runtime_error, "must be greater than zero");
  for (const char* x : {"1e6", "20k", "-1", "", "99999999999999999999999"}) {
    const char* odd[] = {"hog", "-s", "1234", "--max-session-cost", x};
    EXPECT_EXCEPTION_MSG(hog::config(5, odd), std::runtime_error, "isn't a number in range");
  }
  const char* local[] = {"hog", "--max-session-cost", "5"};
  EXPECT_EXCEPTION_MSG(hog::config(3, local), std::runtime_error, "only valid in receive mode");
}

TEST(Hog, ASessionGoesOnWithItsOwnFilesOnly) {
  // hog names a log file '<path>-<number>.log', and looked for '<path>*.log'
  // to go on with: the files of any path that starts the same way, and
  // whatever the path matches when it's read as a pattern
  TempDir tmpDir("/tmp/hobbes-hog-names-XXXXXX");
  const hobbes::storage::statements stmts = {statementOf("x", 0, hobbes::primty("int"))};

  int next = 0;
  auto log = [&](const std::string& path) {
    auto sessions = newSessionGroup(true);
    auto store = openSession(sessions, tmpDir.str() + "/" + path, stmts);
    std::vector<uint8_t> txn;
    appendValue(&txn, uint32_t{0});
    appendValue(&txn, next++);
    hobbes::storage::Transaction t(txn.data(), txn.size());
    store(t);
  };
  auto valuesIn = [&](const std::string& file) {
    std::vector<int> r;
    hobbes::fregion::reader f(tmpDir.str() + "/" + file);
    auto& xs = f.series<int>("x");
    int x = 0;
    while (xs.next(&x)) { r.push_back(x); }
    std::sort(r.begin(), r.end());
    return r;
  };
  using Values = std::vector<int>;

  log("orders_x");
  log("orders");
  log("orders"); // (its own file is the one it goes on with)
  EXPECT_EQ(logFilesIn(tmpDir.str()), size_t{2});
  EXPECT_TRUE(valuesIn("orders_x-0.log") == Values({0}));
  EXPECT_TRUE(valuesIn("orders-0.log") == Values({1, 2}));

  // a path is no pattern
  log("ord*");
  log("ord*");
  log("[o]rders");
  log("orders-0"); // (the files of 'orders' aren't this one's either)
  log("orders");
  EXPECT_EQ(logFilesIn(tmpDir.str()), size_t{5});
  EXPECT_TRUE(valuesIn("orders_x-0.log") == Values({0}));
  EXPECT_TRUE(valuesIn("ord*-0.log") == Values({3, 4}));
  EXPECT_TRUE(valuesIn("[o]rders-0.log") == Values({5}));
  EXPECT_TRUE(valuesIn("orders-0-0.log") == Values({6}));
  EXPECT_TRUE(valuesIn("orders-0.log") == Values({1, 2, 7}));

  EXPECT_TRUE(hobbes::isUniqueFilename("a/b-0.log", "a/b", ".log"));
  EXPECT_TRUE(hobbes::isUniqueFilename("a/b-1234567890.log", "a/b", ".log"));
  EXPECT_TRUE(!hobbes::isUniqueFilename("a/b-.log", "a/b", ".log"));
  EXPECT_TRUE(!hobbes::isUniqueFilename("a/b.log", "a/b", ".log"));
  EXPECT_TRUE(!hobbes::isUniqueFilename("a/b-1-0.log", "a/b", ".log"));
  EXPECT_TRUE(!hobbes::isUniqueFilename("a/b_x-0.log", "a/b", ".log"));
  EXPECT_TRUE(!hobbes::isUniqueFilename("a/b-0.logs", "a/b", ".log"));
  EXPECT_TRUE(!hobbes::isUniqueFilename("a/b-0", "a/b", ".log"));
  EXPECT_TRUE(!hobbes::isUniqueFilename("a/b-+1.log", "a/b", ".log"));
}

TEST(Hog, AStatementCannotHaveANameThatHogUsesItself) {
  using namespace hobbes;
  const MonoTypePtr t = primty("int");

  for (const std::string& name : {std::string("log"), std::string("transactions"), std::string("statements")}) {
    const std::string reserved = "statement name '" + name + "' is reserved";
    const storage::statements stmts = {statementOf("x", 0, t), statementOf(name, 1, t)};

    // however a session is opened, and whether or not it uses the name
    for (const auto cm : {storage::AutoCommit, storage::ManualCommit}) {
      for (const auto sm : {StoredSeries::Raw, StoredSeries::Compressed}) {
        for (const bool consolidate : {false, true}) {
          TempDir tmpDir("/tmp/hobbes-hog-reserved-XXXXXX");
          auto sessions = newSessionGroup(consolidate, sm);
          EXPECT_EXCEPTION_MSG(openSession(sessions, tmpDir.str() + "/", stmts, cm), std::runtime_error, reserved);
          EXPECT_TRUE(std::filesystem::is_empty(tmpDir.str()));
        }
      }
    }

    // and a session from the network is refused before it is acknowledged
    TempDir tmpDir("/tmp/hobbes-hog-reserved-XXXXXX");
    useOwnStatFile();
    size_t acks = 0;
    auto sessions = newSessionGroup(false);
    hog::runRecvConnection(sessions.get(), std::make_unique<AckCountingConnection>(producerStream(stmts), &acks), tmpDir.str() + "/$GROUP/", 1024 * 1024);
    EXPECT_EQ(acks, size_t{0});
    EXPECT_TRUE(std::filesystem::is_empty(tmpDir.str()));
  }

  // names that are only like those are as good as any
  TempDir tmpDir("/tmp/hobbes-hog-reserved-XXXXXX");
  auto sessions = newSessionGroup(false);
  openSession(sessions, tmpDir.str() + "/", {statementOf("log2", 0, t), statementOf("Log", 1, t), statementOf("transaction", 2, t), statementOf("_statements", 3, t)});
  EXPECT_EQ(logFilesIn(tmpDir.str()), size_t{1});
}

TEST(Hog, AFileWhoseSeriesHaveOtherTypesIsNotGoneOnWith) {
  // a file is matched to a session by what it has as 'log' (or 'transactions'),
  // and a statement could once have that name. A manual-commit session with a
  // statement 'log' that looks like the log of {x:int} left a file that matched
  // every auto-commit session of {x:int}, which then couldn't be opened in it:
  // the session ended, and so did each one after it. (hog refuses such a
  // statement now, so what one left is made here.)
  using namespace hobbes;
  TempDir tmpDir("/tmp/hobbes-hog-exact-XXXXXX");
  const std::string dir = tmpDir.str() + "/";
  const storage::statements stmts = {statementOf("x", 0, primty("int"))};
  const MonoTypePtr likeItsLog = Variant::make({Variant::Member("x", primty("int"), 0)});

  const auto leftBehind = [](const std::string& d, const std::vector<std::pair<std::string, MonoTypePtr>>& series) {
    // (without the '/' that d ends with: given that, GCC 8 makes nothing and reports no error)
    std::filesystem::create_directories(std::filesystem::path(d).parent_path());
    cc c;
    writer w(d + "-0.log");
    for (const auto& s : series) {
      StoredSeries(&c, &w, s.first, s.second, 10000);
    }
  };

  leftBehind(dir, {{"log", likeItsLog}});
  EXPECT_EQ(logFilesIn(tmpDir.str()), size_t{1});

  // (twice: the second goes on with the file that the first made)
  for (size_t i = 0; i < 2; ++i) {
    auto sessions = newSessionGroup(true);
    openSession(sessions, dir, stmts);
  }
  EXPECT_EQ(logFilesIn(tmpDir.str()), size_t{2});

  // (and where the file has the session's statement as well, its 'log' is still not the session's)
  const std::string dir2 = tmpDir.str() + "/both/";
  leftBehind(dir2, {{"x", primty("int")}, {"log", likeItsLog}});
  EXPECT_EQ(logFilesIn(dir2), size_t{1});
  for (size_t i = 0; i < 2; ++i) {
    auto sessions = newSessionGroup(true);
    openSession(sessions, dir2, stmts);
  }
  EXPECT_EQ(logFilesIn(dir2), size_t{2});
}

TEST(Hog, AStatementOfLargeValuesGetsShortBatches) {
  // a series takes the space for a batch of values when it's made: 10000 of
  // them, whatever their size, so that declaring a statement was enough to have
  // up to 2GB allocated for it
  using namespace hobbes;
  TempDir tmpDir("/tmp/hobbes-hog-batch-XXXXXX");
  auto bytes = [](long n) { return MonoTypePtr(FixedArray::make(primty("byte"), MonoTypePtr(TLong::make(n)))); };
  auto logFileIn = [](const std::string& dir) {
    for (const auto& e : std::filesystem::recursive_directory_iterator(dir)) {
      if (e.path().extension() == ".log") { return e.path().string(); }
    }
    throw std::runtime_error("no log file in " + dir);
  };
  auto countIn = [](const std::string& file, const std::string& series) {
    cc c;
    c.define("f", "inputFile :: (LoadFile \"" + file + "\" w) => w");
    return static_cast<size_t>(c.compileFn<long()>("size(f." + series + "[:0])")());
  };
  auto logTo = [](const hog::ProcessTxnF& store, size_t valueSize, size_t count) {
    for (size_t i = 0; i < count; ++i) {
      std::vector<uint8_t> txn;
      appendValue(&txn, uint32_t{0});
      txn.resize(txn.size() + valueSize, static_cast<uint8_t>(i));
      storage::Transaction t(txn.data(), txn.size());
      store(t);
    }
  };

  // values of 100KB: 10 to a batch, and a file of a few MB at most where it was 1GB
  {
    const std::string dir = tmpDir.str() + "/large";
    auto sessions = newSessionGroup(false);
    auto store = openSession(sessions, dir + "/", {statementOf("big", 0, bytes(100000))});
    const std::string file = logFileIn(dir);
    EXPECT_TRUE(std::filesystem::file_size(file) < 8 * 1024 * 1024);

    // (and more of them than a batch has room for are stored)
    logTo(store, 100000, 25);
    sessions.reset();
    EXPECT_EQ(countIn(file, "big"), size_t{25});
    EXPECT_EQ(countIn(file, "log"), size_t{25});
  }

  // a value that is more than a batch may be is refused, before a file is made for it
  {
    const std::string dir = tmpDir.str() + "/huge";
    std::filesystem::create_directory(dir);
    auto sessions = newSessionGroup(false);
    EXPECT_EXCEPTION_MSG(openSession(sessions, dir + "/", {statementOf("huge", 0, bytes(2 * 1024 * 1024))}), std::runtime_error, "at most");
    EXPECT_EQ(logFilesIn(dir), size_t{0});
  }

  // values of more than half of what a batch may take get a batch each
  {
    const std::string dir = tmpDir.str() + "/each";
    auto sessions = newSessionGroup(false);
    auto store = openSession(sessions, dir + "/", {statementOf("big", 0, bytes(600000))});
    const std::string file = logFileIn(dir);
    logTo(store, 600000, 3);
    sessions.reset();
    EXPECT_EQ(countIn(file, "big"), size_t{3});
    fregion::reader f(file);
    EXPECT_EQ(fregion::inferBatchSize(f.fileData()->bindings.find("big")->second.type), size_t{1});
  }

  // values of no size are stored as they were too
  {
    const std::string dir = tmpDir.str() + "/none";
    auto sessions = newSessionGroup(false);
    openSession(sessions, dir + "/", {statementOf("u", 0, primty("unit"))});
    sessions.reset();
    fregion::reader f(logFileIn(dir));
    EXPECT_EQ(fregion::inferBatchSize(f.fileData()->bindings.find("u")->second.type), size_t{10000});
  }

  // small values are stored as they were, 10000 to a batch
  {
    const std::string dir = tmpDir.str() + "/small";
    auto sessions = newSessionGroup(false);
    openSession(sessions, dir + "/", {statementOf("x", 0, primty("int"))});
    sessions.reset();
    fregion::reader f(logFileIn(dir));
    EXPECT_EQ(fregion::inferBatchSize(f.fileData()->bindings.find("x")->second.type), size_t{10000});
  }

  // a file from before batches were bounded has series of 10000 values of any
  // size, and a consolidating session still goes on with it
  {
    const std::string dir = tmpDir.str() + "/old";
    std::filesystem::create_directory(dir);
    const std::string file = dir + "/-0.log";
    const MonoTypePtr t = bytes(200);
    {
      cc c;
      writer w(file);
      StoredSeries big(&c, &w, "big", t, 10000);
      StoredSeries log(&c, &w, "log", Variant::make({Variant::Member("big", fileRefTy(big.storageType()), 0)}), 10000);
    }
    {
      auto sessions = newSessionGroup(true);
      auto store = openSession(sessions, dir + "/", {statementOf("big", 0, t)});
      logTo(store, 200, 3);
    }
    EXPECT_EQ(logFilesIn(dir), size_t{1});
    EXPECT_EQ(countIn(file, "big"), size_t{3});

    // (and one made now has shorter batches, and is gone on with as well)
    const std::string dir2 = tmpDir.str() + "/new";
    for (size_t i = 0; i < 2; ++i) {
      auto sessions = newSessionGroup(true);
      auto store = openSession(sessions, dir2 + "/", {statementOf("big", 0, t)});
      logTo(store, 200, 3);
    }
    EXPECT_EQ(logFilesIn(dir2), size_t{1});
    EXPECT_EQ(countIn(logFileIn(dir2), "big"), size_t{6});
    fregion::reader f(logFileIn(dir2));
    EXPECT_EQ(fregion::inferBatchSize(f.fileData()->bindings.find("big")->second.type), size_t{5242});
  }
}

TEST(Hog, AConsolidatedSessionCanBeJoinedWhileAnotherIsPrepared) {
  TempDir tmpDir("/tmp/hobbes-hog-join-XXXXXX");
  const std::string dir = tmpDir.str() + "/";
  auto sessions = newSessionGroup(true);
  const hobbes::storage::statements ready = {statementOf("ready", 0, hobbes::primty("int"))};
  const hobbes::storage::statements slow  = {statementOf("slow",  0, hobbes::primty("long"))};
  EXPECT_EQ(acksFor(sessions, tmpDir.str(), ready), size_t{2});

  std::future<void> preparing, joining;
  bool joined = false;
  size_t acks = 0;
  {
    // nothing can be prepared while this thread has the compiler
    hobbes::hlock compiler;
    preparing = std::async(std::launch::async, [&] { openSession(sessions, dir, slow); });
    std::this_thread::sleep_for(std::chrono::milliseconds(200));
    joining = std::async(std::launch::async, [&] { acks = acksFor(sessions, tmpDir.str(), ready); }); // (over the network)
    joined  = joining.wait_for(std::chrono::seconds(10)) == std::future_status::ready;
  }
  preparing.get();
  joining.get();
  EXPECT_TRUE(joined);
  EXPECT_EQ(acks, size_t{2});
  EXPECT_EQ(logFilesIn(tmpDir.str()), size_t{2});
}

TEST(Hog, ConnectionsOpeningOneConsolidatedSessionShareIt) {
  TempDir tmpDir("/tmp/hobbes-hog-share-XXXXXX");
  const std::string dir = tmpDir.str() + "/";
  auto sessions = newSessionGroup(true);

  auto openAtOnce = [&](const hobbes::storage::statements& stmts) {
    std::vector<std::future<void>> fs;
    {
      hobbes::hlock compiler; // (so that they all arrive before the first is done)
      for (size_t i = 0; i < 4; ++i) {
        fs.push_back(std::async(std::launch::async, [&] { openSession(sessions, dir, stmts); }));
      }
      std::this_thread::sleep_for(std::chrono::milliseconds(200));
    }
    size_t failures = 0;
    for (auto& f : fs) {
      try { f.get(); } catch (const std::exception&) { ++failures; }
    }
    return failures;
  };

  EXPECT_EQ(openAtOnce({statementOf("s", 0, hobbes::primty("int"))}), size_t{0});
  EXPECT_EQ(logFilesIn(tmpDir.str()), size_t{1});

  // one that can't be prepared fails for each of them, and leaves none waiting
  EXPECT_EQ(openAtOnce({statementOf("s", 0, hobbes::MonoTypePtr(hobbes::TString::make("not storable")))}), size_t{4});
  EXPECT_EQ(logFilesIn(tmpDir.str()), size_t{1});
}

namespace {

// Sends a file over one end of a socketpair, from a thread of its own so that
// a send that never ends fails its test instead of hanging it. The connection
// is closed when the send is over, which ends what 'receive' reads.
class FileSend {
public:
  // (the file's position is moved to 'pos' first)
  explicit FileSend(const std::string& path, off_t pos = 0) {
    int fds[2] = {-1, -1};
    const int file = ::open(path.c_str(), O_RDONLY);
    if (file < 0 || ::lseek(file, pos, SEEK_SET) != pos || ::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) != 0) {
      throw std::runtime_error("couldn't prepare to send '" + path + "'");
    }
    this->peer = fds[1];
    struct timeval timeout = {10, 0};
    setsockopt(this->peer, SOL_SOCKET, SO_RCVTIMEO, &timeout, sizeof(timeout));

    std::promise<bool> result;
    this->result = result.get_future();
    this->sender = std::thread([file, s = fds[0]](std::promise<bool> result) {
      bool sent = false;
      {
        hog::DefaultNetConnection c(s);
        sent = c.sendFile(file);
      }
      ::close(file);
      result.set_value(sent);
    }, std::move(result));
  }

  ~FileSend() {
    hangUp();
    if (ended()) {
      this->sender.join();
    } else {
      this->sender.detach();
    }
  }

  FileSend(const FileSend&) = delete;
  void operator=(const FileSend&) = delete;

  // up to 'n' bytes, or fewer if the connection is closed (or goes quiet)
  std::string receive(size_t n) {
    std::string r;
    std::vector<char> buf(65536);
    while (r.size() < n) {
      const ssize_t k = ::recv(this->peer, buf.data(), std::min(buf.size(), n - r.size()), 0);
      if (k <= 0) {
        break;
      }
      r.append(buf.data(), k);
    }
    return r;
  }
  std::string receiveAll() { return receive(std::numeric_limits<size_t>::max()); }

  void hangUp() {
    if (this->peer != -1) {
      ::close(this->peer);
      this->peer = -1;
    }
  }

  void interrupt() { pthread_kill(this->sender.native_handle(), SIGUSR1); }

  bool ended() { return !this->result.valid() || this->result.wait_for(std::chrono::seconds(10)) == std::future_status::ready; }
  bool succeeded() { return this->result.get(); }

private:
  int               peer = -1;
  std::future<bool> result;
  std::thread       sender;
};

// installs a signal handler (without SA_RESTART), and puts the old one back
class SignalHandler {
public:
  SignalHandler(int sig, void (*f)(int)) : sig(sig) {
    struct sigaction a;
    memset(&a, 0, sizeof(a));
    a.sa_handler = f;
    sigaction(sig, &a, &this->old);
  }
  ~SignalHandler() { sigaction(this->sig, &this->old, nullptr); }
private:
  int              sig;
  struct sigaction old;
};

std::string writeBytes(const std::string& path, size_t n) {
  std::string bytes(n, '\0');
  for (size_t i = 0; i < n; ++i) {
    bytes[i] = static_cast<char>((i * 131 + (i >> 9)) & 0xff);
  }
  std::ofstream(path, std::ios::binary) << bytes;
  return bytes;
}

std::string framed(const std::string& body) {
  const auto f = BufferConnection::frame(body);
  return std::string(f.begin(), f.end());
}

// more than a socket will hold, so that sending it has to wait for the receiver
const size_t largeFile = 8 * 1024 * 1024;

std::atomic<int> interruptions{0};

}

TEST(Hog, SendFileSendsTheWholeFileOnceAndEnds) {
  SignalHandler ignorePipe(SIGPIPE, SIG_IGN); // (as hog does)
  TempDir tmpDir("/tmp/hobbes-hog-sendfile-XXXXXX");
  const std::string path = tmpDir.str() + "/file";

  for (size_t size : {size_t{0}, size_t{1}, size_t{4096}, size_t{4097}, size_t{100001}, largeFile + 17}) {
    const std::string bytes = writeBytes(path, size);
    FileSend s(path);
    EXPECT_TRUE(s.receiveAll() == framed(bytes));
    EXPECT_TRUE(s.ended());
    EXPECT_TRUE(s.succeeded());
  }

  // all of it, wherever the descriptor was left
  const std::string bytes = writeBytes(path, 10000);
  FileSend s(path, 5000);
  EXPECT_TRUE(s.receiveAll() == framed(bytes));
  EXPECT_TRUE(s.ended());
  EXPECT_TRUE(s.succeeded());
}

TEST(Hog, SendFileFailsIfTheFileIsCutShort) {
  SignalHandler ignorePipe(SIGPIPE, SIG_IGN); // (as hog does)
  TempDir tmpDir("/tmp/hobbes-hog-sendfile-XXXXXX");
  const std::string path = tmpDir.str() + "/file";
  writeBytes(path, largeFile);

  FileSend s(path);
  // (once the size has come, the file's size has been read)
  EXPECT_EQ(s.receive(sizeof(uint64_t)).size(), sizeof(uint64_t));
  std::filesystem::resize_file(path, largeFile / 2);
  EXPECT_TRUE(s.receiveAll().size() <= largeFile / 2);
  EXPECT_TRUE(s.ended());
  EXPECT_TRUE(!s.succeeded());
}

TEST(Hog, SendFileFailsIfTheReceiverGoesAway) {
  SignalHandler ignorePipe(SIGPIPE, SIG_IGN); // (as hog does)
  TempDir tmpDir("/tmp/hobbes-hog-sendfile-XXXXXX");
  const std::string path = tmpDir.str() + "/file";
  writeBytes(path, largeFile);

  FileSend s(path);
  EXPECT_EQ(s.receive(10000).size(), size_t{10000});
  s.hangUp();
  EXPECT_TRUE(s.ended());
  EXPECT_TRUE(!s.succeeded());
}

TEST(Hog, SendFileGoesOnAfterASignal) {
  SignalHandler ignorePipe(SIGPIPE, SIG_IGN); // (as hog does)
  SignalHandler count(SIGUSR1, [](int) { ++interruptions; });
  TempDir tmpDir("/tmp/hobbes-hog-sendfile-XXXXXX");
  const std::string path = tmpDir.str() + "/file";
  const std::string expected = framed(writeBytes(path, largeFile));

  FileSend s(path);
  interruptions = 0;
  std::string received;
  for (size_t i = 0; i < 50; ++i) {
    // (by then it waits for room in the socket, which this makes a little of)
    std::this_thread::sleep_for(std::chrono::milliseconds(2));
    s.interrupt();
    received += s.receive(20000);
  }
  received += s.receiveAll();
  EXPECT_TRUE(interruptions > 0);
  EXPECT_TRUE(received == expected);
  EXPECT_TRUE(s.ended());
  EXPECT_TRUE(s.succeeded());
}

TEST(Hog, SessionDirectoryDateIsTheLocalDateOfTheGivenTime) {
  // noon local time on a known day, so the expected directory is the same in every time zone
  auto localNoon = [](int y, int mon, int d) {
    tm t;
    memset(&t, 0, sizeof(t));
    t.tm_year  = y - 1900;
    t.tm_mon   = mon - 1;
    t.tm_mday  = d;
    t.tm_hour  = 12;
    t.tm_isdst = -1;
    return mktime(&t);
  };

  EXPECT_EQ(hog::instantiateDir("grp", "/data/$GROUP/$DATE/", localNoon(2024, 3, 5)),   std::string("/data/grp/2024.03.05/"));
  EXPECT_EQ(hog::instantiateDir("grp", "/data/$GROUP/$DATE/", localNoon(2025, 12, 31)), std::string("/data/grp/2025.12.31/"));
  EXPECT_EQ(hog::instantiateDir("grp", "/data/$DATE/$GROUP",  localNoon(1999, 10, 10)), std::string("/data/1999.10.10/grp"));
  EXPECT_EQ(hog::instantiateDir("grp", "/data/$GROUP/",       localNoon(2024, 3, 5)),   std::string("/data/grp/"));

  // sessions opened on several threads at once each get the date of their own time
  static const size_t threadCount = 8;
  std::atomic<size_t> wrong(0);
  std::vector<std::thread> ts;
  for (size_t i = 0; i < threadCount; ++i) {
    ts.emplace_back([&wrong, &localNoon, i]() {
      const int         day  = 10 + static_cast<int>(i);
      const time_t      when = localNoon(2024, 3, day);
      const std::string want = "/data/grp/2024.03." + hobbes::str::from(day);
      for (size_t k = 0; k < 2000; ++k) {
        if (hog::instantiateDir("grp", "/data/$GROUP/$DATE", when) != want) { ++wrong; }
      }
    });
  }
  for (auto& t : ts) { t.join(); }
  EXPECT_EQ(wrong.load(), size_t(0));
}

TEST(Hog, GroupHostHoldsOffAfterAnAcceptThatFails) {
  // A connection that accept() can't take (hog is out of descriptors, say)
  // stays waiting, and its socket readable. The event loop called the handler
  // again on every pass for as long as that lasted, and each call printed
  // "new connection" for a connection that there wasn't.
  //
  // (accept() is made to fail here, rather than by using up descriptors. The
  // timer that has sockets watched again runs once for each time that they
  // are left, see hobbes::AcceptPause, and not for the life of the thread. A
  // test that returned with a socket just left, or just closed while it was
  // left, would leave one such timer due on this thread, and whichever test
  // stepped this thread's loop next would run it: on Linux that step may wait
  // up to 100ms for it, and on macOS it returns as if for an event. This one
  // ends with a connection accepted after the last time a socket was left,
  // which is after that timer ran, so it leaves none)
  int    failWith = EMFILE; // what accept() fails with, if not 0
  bool   failOnce = false;
  size_t failed   = 0;      // how many times it failed
  size_t heldOff  = 0;      // and how many of those have the socket left for a while
  const hog::AcceptF acceptF = [&](int s) {
    if (failWith != 0) {
      errno = failWith;
      ++failed;
      if (failWith != EINTR && failWith != ECONNABORTED) { ++heldOff; }
      if (failOnce) { failWith = 0; }
      return -1;
    }
    return ::accept(s, nullptr, nullptr);
  };

  // (hog writes what it has to say to its standard output)
  std::ostringstream said;
  struct Capture {
    explicit Capture(std::ostream& to) : was(std::cout.rdbuf(to.rdbuf())) { }
    ~Capture() { std::cout.rdbuf(was); }
    Capture(const Capture&) = delete;
    Capture& operator=(const Capture&) = delete;
    std::streambuf* was;
  } capture(said);
  auto count = [&](const std::string& what) {
    const std::string text = said.str();
    size_t n = 0;
    for (size_t i = text.find(what); i != std::string::npos; i = text.find(what, i + 1)) { ++n; }
    return n;
  };

  // one pass of the event loop, with or without anything for it to do
  auto pass = []() {
    bool passed = false;
    hobbes::stepEventLoop(0, [&]() { const bool stop = passed; passed = true; return stop; });
  };

  // How often a socket has been watched again since here. A failed accept()
  // has the handler not called until then, so however long a pass of the loop
  // takes there is at most one more failure than this, and a socket is watched
  // again only after a failure.
  const size_t watchedBefore = hog::groupHostsWatchedAgain();
  auto watchedAgain = [&]() { return hog::groupHostsWatchedAgain() - watchedBefore; };

  const std::string failure = "failed to accept a connection for 'hogtaccept': ";
  const std::string again   = "accepting connections for 'hogtaccept' again";
  {
    TestGroupHost h("hogtaccept", acceptF);
    TestRegistrar c(h);
    EXPECT_TRUE(h.until([&]() { return failed >= 1; }));

    // the connection is still waiting, and the loop goes round: a pass used to
    // be a call, and a line (this many passes, so that it ends either way)
    for (size_t i = 0; i < 20; ++i) {
      pass();
    }
    EXPECT_TRUE(failed <= 1 + watchedAgain());
    EXPECT_TRUE(watchedAgain() <= failed);
    EXPECT_EQ(count("new connection"), size_t{0});

    // the socket is watched again, and the connection is tried again, a few
    // times: the handler is called only if it is, and that it failed is said once
    EXPECT_TRUE(h.until([&]() { return failed >= 4; }));
    EXPECT_TRUE(watchedAgain() >= 3);
    EXPECT_TRUE(failed <= 1 + watchedAgain());
    EXPECT_EQ(count(failure + strerror(EMFILE)), size_t{1});
    EXPECT_EQ(count(failure), size_t{1});
    EXPECT_TRUE(h.connections.empty());

    // (and once more if it fails for another reason)
    {
      const size_t failedBefore = failed;
      failWith = ENFILE;
      EXPECT_TRUE(h.until([&]() { return failed >= failedBefore + 3; }));
      EXPECT_EQ(count(failure + strerror(ENFILE)), size_t{1});
      EXPECT_EQ(count(failure), size_t{2});
      EXPECT_EQ(count(again), size_t{0});
    }

    // the connection is accepted once it can be, which is said as well
    failWith = 0;
    EXPECT_TRUE(h.until([&]() { return h.connections.size() == 1; }));
    EXPECT_EQ(count("new connection for 'hogtaccept'"), size_t{1});
    EXPECT_EQ(count(again), size_t{1});
    EXPECT_EQ(count(failure), size_t{2});
    EXPECT_TRUE(failed <= 1 + watchedAgain());
    EXPECT_TRUE(watchedAgain() <= failed);

    // an accept() that was interrupted, or found the connection gone, is just
    // tried again: nothing is said and the socket stays watched
    const size_t failedBefore = failed, watchedSoFar = watchedAgain();
    for (int err : {EINTR, ECONNABORTED}) {
      failWith = err;
      failOnce = true;
      TestRegistrar d(h);
      EXPECT_TRUE(h.until([&]() { return h.connections.size() == 2; }));
      d.disconnect();
      EXPECT_TRUE(h.until([&]() { return h.connections.size() == 1; }));
    }
    EXPECT_EQ(failed, failedBefore + 2);
    EXPECT_EQ(watchedAgain(), watchedSoFar);
    EXPECT_EQ(count(failure), size_t{2});
    EXPECT_EQ(count(again), size_t{1});
    EXPECT_EQ(count("new connection for 'hogtaccept'"), size_t{3});
  }

  // a host that is closed while its socket is not watched is forgotten, and
  // whatever has its descriptor next is left as it is
  failWith = EMFILE;
  failOnce = false;
  {
    const size_t failedBefore = failed;
    TestGroupHost gone("hogtacceptgone", acceptF);
    TestRegistrar c(gone);
    EXPECT_TRUE(gone.until([&]() { return failed > failedBefore; }));
  }
  failWith = 0;
  {
    TestGroupHost next("hogtacceptnext", acceptF);
    TestRegistrar c(next);
    EXPECT_TRUE(next.until([&]() { return next.connections.size() == 1; }));
    EXPECT_EQ(count("accepting connections for "), size_t{1});

    // (ticks go by with the socket that was closed nowhere to be found, and
    // this one is held off and watched again like the first)
    failWith = EMFILE;
    const size_t failedBefore = failed;
    TestRegistrar d(next);
    EXPECT_TRUE(next.until([&]() { return failed >= failedBefore + 3; }));
    failWith = 0;
    EXPECT_TRUE(next.until([&]() { return next.connections.size() == 2; }));
    EXPECT_EQ(count("accepting connections for 'hogtacceptnext' again"), size_t{1});
  }
  // each time that a socket was watched again, it had been left for a failure
  EXPECT_TRUE(watchedAgain() <= heldOff);
  EXPECT_EQ(count("can't "), size_t{0});
}

namespace {
// Runs `body` in a child process and gives back what it returns (-1 if the
// child could not be made, died or hung). requireNetREPLAuthentication() cannot
// be undone, so a test of it must not make the call in the process that runs
// the rest of the suite.
int inAChildThatRequiresAuth(int (*body)()) {
  std::cout.flush();
  std::cerr.flush();
  pid_t pid = fork();
  if (pid == -1) {
    return -1;
  }
  if (pid == 0) {
    int r = 99;
    try {
      r = body();
    } catch (...) {
    }
    _exit(r);
  }
  int ws = 0;
  const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(60);
  for (;;) {
    pid_t w = waitpid(pid, &ws, WNOHANG);
    if (w == pid) break;
    if ((w == -1 && errno != EINTR) || std::chrono::steady_clock::now() >= deadline) {
      kill(pid, SIGKILL);
      while (waitpid(pid, &ws, 0) == -1 && errno == EINTR) { }
      return -1;
    }
    std::this_thread::sleep_for(std::chrono::milliseconds(5));
  }
  return WIFEXITED(ws) ? WEXITSTATUS(ws) : -1;
}

template <typename F>
bool refusedForWantOfAuth(F f, const char* what) {
  try {
    f();
  } catch (std::runtime_error& ex) {
    return strstr(ex.what(), what) != nullptr;
  } catch (...) {
  }
  return false;
}

int builtInHogTransportWhereAuthIsRequired() {
  const char* msg = "requires an authenticated transport";
  hobbes::requireNetREPLAuthentication();

  if (!refusedForWantOfAuth([] { hog::createNetServer("127.0.0.1:0"); }, msg)) return 1;
  if (!refusedForWantOfAuth([] { hog::createNetConnection("127.0.0.1:1"); }, msg)) return 2;

  // a transport that the program installs is the program's business
  static bool listened = false, connected = false;
  hog::setNetServerFactory([](const std::string&) { listened = true; return std::unique_ptr<hog::NetServer>(); });
  hog::setNetConnectionFactory([](const std::string&) { connected = true; return std::unique_ptr<hog::NetConnection>(); });
  hog::createNetServer("127.0.0.1:0");
  hog::createNetConnection("127.0.0.1:1");
  if (!listened) return 3;
  if (!connected) return 4;

  // and without one the built-in transport is refused again
  hog::setNetServerFactory(hog::NetServerFactory());
  hog::setNetConnectionFactory(hog::NetConnectionFactory());
  if (!refusedForWantOfAuth([] { hog::createNetServer("127.0.0.1:0"); }, msg)) return 5;
  if (!refusedForWantOfAuth([] { hog::createNetConnection("127.0.0.1:1"); }, msg)) return 6;
  return 0;
}
}

// hog's built-in transport authenticates nobody, so a process that requires
// authentication neither listens nor sends with it.
TEST(Hog, BuiltInTransportIsRefusedWhereAuthIsRequired) {
#ifndef HOBBES_REQUIRE_NETREPL_AUTH
  EXPECT_TRUE(!hobbes::netREPLRequiresAuthentication());
  EXPECT_EQ(inAChildThatRequiresAuth(&builtInHogTransportWhereAuthIsRequired), 0);
  EXPECT_TRUE(!hobbes::netREPLRequiresAuthentication());
#else
  // a build with the option starts that way
  EXPECT_TRUE(hobbes::netREPLRequiresAuthentication());
  EXPECT_EQ(inAChildThatRequiresAuth(&builtInHogTransportWhereAuthIsRequired), 0);
#endif
}

namespace {
bool hasTransport(const std::string& n) {
  const auto ts = hog::netTransports();
  return std::find(ts.begin(), ts.end(), n) != ts.end();
}

// in a child, because a registered transport stays registered and a
// requirement for authentication stays required
int namedHogTransports() {
  static bool listened = false, connected = false;
  const auto server     = [](const std::string&) { listened = true; return std::unique_ptr<hog::NetServer>(); };
  const auto connection = [](const std::string&) { connected = true; return std::unique_ptr<hog::NetConnection>(); };

  // --auth was not given, or names nothing
  if (!refusedForWantOfAuth([] { hog::selectNetTransport(""); }, "needs --auth <mode>")) return 1;
  if (!refusedForWantOfAuth([] { hog::selectNetTransport("kerberos"); }, "--auth kerberos is not a transport of this program")) return 2;

  // "none" is the built-in one and no other
  if (!refusedForWantOfAuth([&] { hog::registerNetTransport("none", server, connection); }, "cannot be registered")) return 3;
  if (!refusedForWantOfAuth([&] { hog::registerNetTransport("", server, connection); }, "cannot be registered")) return 4;
  if (!refusedForWantOfAuth([&] { hog::registerNetTransport("kerberos", hog::NetServerFactory(), connection); }, "needs a server factory")) return 5;

  hog::registerNetTransport("kerberos", server, connection);
  if (!hasTransport("kerberos")) return 6;
  hog::selectNetTransport("kerberos");
  hog::createNetServer("127.0.0.1:0");
  hog::createNetConnection("127.0.0.1:1");
  if (!listened || !connected) return 7;

#ifndef HOBBES_REQUIRE_NETREPL_AUTH
  // without a requirement, "none" is there to be asked for, and puts the
  // built-in transport back (this server binds a port of the kernel's choosing)
  if (!hasTransport("none")) return 8;
  hog::selectNetTransport("none");
  listened = false;
  if (hog::createNetServer("0") == nullptr || listened) return 9;
#endif

  hobbes::requireNetREPLAuthentication();
  if (hasTransport("none")) return 10;
  if (!refusedForWantOfAuth([] { hog::selectNetTransport("none"); }, "--auth none is refused")) return 11;
  if (!refusedForWantOfAuth([] { hog::selectNetTransport(""); }, "one of: kerberos")) return 12;
  listened = connected = false;
  hog::selectNetTransport("kerberos");
  hog::createNetServer("127.0.0.1:0");
  hog::createNetConnection("127.0.0.1:1");
  if (!listened || !connected) return 13;
  return 0;
}
}

// hog is told with --auth how its network peers are authenticated: "none" for
// the built-in transport, unless authentication is required, or a transport
// that the program registered.
// A segment is acknowledged when all of it has been read, which is when its
// compressed data has ended. Data that stops before that is a file that was
// cut off: it was refused when it stopped after some of what it held had come
// out, and taken as a segment of nothing when it stopped before any had.
TEST(Hog, ASegmentIsAcknowledgedOnlyWhenItsCompressedDataHasEnded) {
  TempDir tmpDir("/tmp/hobbes-hog-segment-end-XXXXXX");
  const std::string dir = tmpDir.str();
  const hobbes::storage::statements stmts = {statementOf("S", 0, hobbes::primty("long"))};

  // a segment of two transactions, each one statement, and a segment of none
  std::vector<uint8_t> txn;
  appendValue(&txn, uint32_t{0});
  appendValue(&txn, uint64_t{42});
  std::vector<uint8_t> txns;
  appendSized(&txns, txn);
  appendSized(&txns, txn);
  const std::vector<uint8_t> whole = zlibCompress(txns);
  const std::vector<uint8_t> none  = zlibCompress(std::vector<uint8_t>{});

  // whole segments, and two in one frame (as a file that was appended to is)
  EXPECT_EQ(acksForSegment(dir, stmts, whole), size_t{1});
  EXPECT_EQ(acksForSegment(dir, stmts, none), size_t{1});
  std::vector<uint8_t> two = whole;
  two.insert(two.end(), whole.begin(), whole.end());
  EXPECT_EQ(acksForSegment(dir, stmts, two), size_t{1});

  // the same cut off: after the header of a gzip file and of zlib data, a
  // byte before the end, and at each length between
  EXPECT_EQ(acksForSegment(dir, stmts, std::vector<uint8_t>{0x1f, 0x8b, 8, 0, 0, 0, 0, 0, 0, 3}), size_t{0});
  EXPECT_EQ(acksForSegment(dir, stmts, std::vector<uint8_t>(whole.begin(), whole.begin() + 2)), size_t{0});
  EXPECT_EQ(acksForSegment(dir, stmts, std::vector<uint8_t>(whole.begin(), whole.end() - 1)), size_t{0});
  EXPECT_EQ(acksForSegment(dir, stmts, std::vector<uint8_t>(none.begin(), none.end() - 1)), size_t{0});
  size_t taken = 0;
  for (size_t n = 0; n < whole.size(); ++n) {
    taken += acksForSegment(dir, stmts, std::vector<uint8_t>(whole.begin(), whole.begin() + static_cast<std::ptrdiff_t>(n)));
  }
  EXPECT_EQ(taken, size_t{0});
  // (and the second of two)
  EXPECT_EQ(acksForSegment(dir, stmts, std::vector<uint8_t>(two.begin(), two.end() - 1)), size_t{0});
  EXPECT_EQ(acksForSegment(dir, stmts, std::vector<uint8_t>(two.begin(), two.begin() + static_cast<std::ptrdiff_t>(whole.size()) + 2)), size_t{0});

  // A segment that inflates to exactly the megabyte that the receiver
  // inflates at a time, and to two of them: the data may fill the buffer
  // before zlib has said that it ended, and then the next buffer has nothing
  // in it. That is the end of whole data, and every transaction is stored.
  const size_t bufferBytes = 1024 * 1024;
  for (size_t buffers = 1; buffers <= 2; ++buffers) {
    // (a transaction of n statements is 8 + 12n bytes, and of one is 20: some
    //  of one, and then one of as many as fill what is left)
    size_t ones = 1;
    while ((buffers * bufferBytes - 20 * ones - 8) % 12 != 0) { ++ones; }
    const size_t statements = (buffers * bufferBytes - 20 * ones - 8) / 12;
    std::vector<uint8_t> large;
    for (size_t i = 0; i < statements; ++i) {
      appendValue(&large, uint32_t{0});
      appendValue(&large, uint64_t{i * 2654435761ULL});
    }
    std::vector<uint8_t> filling;
    for (size_t i = 0; i < ones; ++i) { appendSized(&filling, txn); }
    appendSized(&filling, large);
    EXPECT_EQ(filling.size(), buffers * bufferBytes);

    TempDir fillDir("/tmp/hobbes-hog-segment-fill-XXXXXX");
    std::vector<uint8_t> stream = producerStream(stmts, {});
    const size_t opening = acksForStream(fillDir.str() + "/o", stream);
    appendFrame(&stream, zlibCompress(filling));
    EXPECT_EQ(acksForStream(fillDir.str() + "/s", stream), opening + 1);

    size_t stored = 0;
    for (const auto& e : std::filesystem::recursive_directory_iterator(fillDir.str() + "/s")) {
      if (e.path().extension() == ".log") {
        hobbes::cc c;
        c.define("f", "inputFile :: (LoadFile \"" + e.path().string() + "\" w) => w");
        stored += static_cast<size_t>(c.compileFn<long()>("size(f.S[:0])")());
      }
    }
    EXPECT_EQ(stored, statements + ones);
  }
}

TEST(Hog, AuthArgumentNamesTheTransport) {
  const char* recv[] = {"hog", "-s", "1234", "--auth", "none"};
  EXPECT_EQ(hog::config(5, recv).auth, std::string("none"));
  const char* send[] = {"hog", "-g", "G", "-p", "1", "100", "localhost:1234", "--auth", "kerberos"};
  EXPECT_EQ(hog::config(9, send).auth, std::string("kerberos"));
  const char* unset[] = {"hog", "-s", "1234"};
  EXPECT_EQ(hog::config(3, unset).auth, std::string(""));
  const char* missing[] = {"hog", "-s", "1234", "--auth"};
  EXPECT_EXCEPTION_MSG(hog::config(4, missing), std::runtime_error, "no authentication mode specified");

  EXPECT_EQ(inAChildThatRequiresAuth(&namedHogTransports), 0);
}

TEST(Hog, ABoolIsReadOutOfATransactionAsItsLowBit) {
  // The value read here is the one that goes into the log, where the code that
  // reads it may index by a bool. So a bool is 0 or 1 whatever byte a producer
  // sends for it, and whatever type it is sent inside of.
  hobbes::cc c;
  c.bind("hstoreCanRead",              &hog::hstoreCanRead);
  c.bind("hstoreCanMake",              &hog::hstoreCanMake);
  c.bind("hstoreUnsafeRead",           &hog::hstoreUnsafeRead);
  c.bind("hstoreUnsafeReadFixedArray", &hog::hstoreUnsafeReadFixedArray);
  hog::compileBootCode(c);
  hobbes::compile(&c, c.readModule("data Flags = [:bool|2:]"));

  const std::string sent("\x05\xfe", 2), kept("\x01\x00", 2);
  const std::string len1("\1\0\0\0\0\0\0\0", 8), len2("\2\0\0\0\0\0\0\0", 8), tag1("\1\0\0\0", 4);

  // (the type, the bytes sent for a value of it, and the bytes of that value in memory)
  const struct { std::string ty, txn, value; } cases[] = {
    {"{x:bool}",                     "\x05",           "\x01"},
    {"{x:bool, y:bool}",             sent,             kept},
    {"{x:byte, y:bool}",             "\x05\x05",       "\x05\x01"},
    {"(bool*byte)",                  "\x05\x05",       "\x01\x05"},
    {"{x:{y:bool}, z:bool}",         sent,             kept},
    {"{x:byte, y:[:bool|2:]}",       "\x05" + sent,    "\x05" + kept},
    {"{x:byte, y:Flags}",            "\x05" + sent,    "\x05" + kept},
    {"[:bool|2:]",                   sent,             kept},
    {"[:{x:bool}|2:]",               sent,             kept},
    {"[:[:bool|2:]|2:]",             sent + sent,      kept + kept},
    {"[:(penum bool |A, B|)|2:]",    sent,             kept},
    {"[bool]",                       len2 + sent,      len2 + kept},
    {"[byte]",                       len2 + sent,      len2 + sent},
    {"[{x:bool}]",                   len2 + sent,      len2 + kept},
    {"[[:bool|2:]]",                 len1 + sent,      len1 + kept},
    {"[{x:bool, y:byte}]",           len1 + sent,      len1 + "\x01\xfe"},
    {"|x:int, y:bool|",              tag1 + "\x05",    tag1 + "\x01"},
    {"|x:int, y:[:bool|2:]|",        tag1 + sent,      tag1 + kept}
  };

  for (const auto& t : cases) {
    auto read = c.compileFn<const char*(hobbes::storage::Transaction*)>("txn", "either(hstoreRead(txn) :: (()+" + t.ty + "), newPrim(), \\x.unsafeCast(x))");
    hobbes::storage::Transaction txn(reinterpret_cast<const uint8_t*>(t.txn.data()), t.txn.size());
    EXPECT_TRUE(std::string(read(&txn), t.value.size()) == t.value);
    EXPECT_FALSE(txn.canRead(1));
  }

  // (the length of an array is up to the producer, so cutting each bool in it down can't take stack for each)
  const size_t n = 2000000;
  std::string many(sizeof(n) + n, '\x03');
  memcpy(&many[0], &n, sizeof(n));
  auto readMany = c.compileFn<const char*(hobbes::storage::Transaction*)>("txn", "either(hstoreRead(txn) :: (()+[bool]), newPrim(), \\x.unsafeCast(x))");
  hobbes::storage::Transaction txn(reinterpret_cast<const uint8_t*>(many.data()), many.size());
  EXPECT_TRUE(std::string(readMany(&txn) + sizeof(n), n) == std::string(n, '\x01'));
}
