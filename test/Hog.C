#include "test.H"

#include "../bin/hog/config.H"
#include "../bin/hog/batchrecv.H"
#include "../bin/hog/batchsend.H"
#include "../bin/hog/local.H"
#include "../bin/hog/netconnection.H"
#include "../bin/hog/network.H"
#include "../bin/hog/queuesession.H"
#include "../bin/hog/session.H"
#include "../bin/hog/stat.H"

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
#include <map>
#include <memory>
#include <mutex>
#include <random>
#include <stdexcept>
#include <string>
#include <thread>
#include <vector>

#include <csignal>
#include <fcntl.h>
#include <sys/file.h>
#include <sys/resource.h>
#include <sys/stat.h>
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

  hobbes::storage::QueueConnection connect() const { return hobbes::storage::consumeQueue(this->shmname); }

  static const size_t queueSize = 10;

  std::string                 group;
  hobbes::storage::ProcThread id;
  std::string                 shmname;
private:
  std::unique_ptr<hobbes::storage::writer> writer;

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
    memcpy(p + this->writer->config().valuesz - sizeof(end), &end, sizeof(end));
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
  const std::string held = tmpDir.str() + "/held.log";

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
