#include "test.H"

#include "../bin/hog/config.H"
#include "../bin/hog/batchrecv.H"
#include "../bin/hog/hstore_bridge.H"
#include "../bin/hog/netconnection.H"
#include "../bin/hog/session.H"
#include "../bin/hog/typecost.H"

#include <hobbes/eval/hlock.H>

#include <chrono>
#include <cerrno>
#include <cstring>
#include <filesystem>
#include <fstream>
#include <future>
#include <limits>
#include <stdexcept>
#include <string>
#include <thread>
#include <vector>

#include <fcntl.h>
#include <sys/file.h>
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
