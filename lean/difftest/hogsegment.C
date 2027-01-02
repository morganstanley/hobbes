/*
 * The group LeanHogSegment: has the model of hog's reader of a batch segment
 * (lean/HobbesCore/HogSegment.lean) checked against the one in
 * bin/hog/batchrecv.C.
 *
 * With HOBBES_LEAN_HOGSEGMENT naming a file, it has runRecvConnection read
 * sessions from a peer of its own: a group name, a frame of gzip data that
 * describes the session, and frames that are segments of transactions. The
 * frames are whole, cut short, of data that was cut short or had a length
 * changed, of several gzip members, and read under limits they pass. The
 * session group is its own too, and notes what the receiver hands it. For
 * each frame it writes a line
 *
 *   init LIMIT BUFFERS refused
 *   init LIMIT BUFFERS ok QOS CM COUNT HASH
 *   seg LIMIT BUFFERS refused
 *   seg LIMIT BUFFERS ok HASH LENGTH,...
 *
 * BUFFERS is what zlib inflates the frame to, a buffer of the receiver's at a
 * time (hex, with a run of 00 or ff bytes as zN or yN; '-' for a buffer of none and '!'
 * where there is none). HASH is of the statements read, written as a sender
 * writes them, or of the transactions handed on, one after another. And for
 * names, what isValidGroupName and checkStatementName say:
 *
 *   group HEX 0|1
 *   name HEX 0|1
 *
 * 'difftest --hogsegment' has the model read the same buffers and names, and
 * compares.
 */
#include <hobbes/hobbes.H>
#include "test.H"
#include "../../bin/hog/batchrecv.H"
#include "../../bin/hog/netconnection.H"
#include "../../bin/hog/path.H"
#include "../../bin/hog/session.H"
#include "../../bin/hog/stat.H"

#include <algorithm>
#include <cerrno>
#include <cstdlib>
#include <cstring>
#include <filesystem>
#include <fstream>
#include <string>
#include <vector>

#include <unistd.h>
#include <zlib.h>

namespace {

using Bytes = std::vector<uint8_t>;
using hobbes::storage::statement;
using hobbes::storage::statements;

std::string hex(const uint8_t* p, size_t n) {
  static const char* ds = "0123456789abcdef";
  std::string r;
  for (size_t i = 0; i < n; ++i) {
    r.push_back(ds[p[i] >> 4]);
    r.push_back(ds[p[i] & 0x0f]);
  }
  return r;
}
std::string hexOr(const std::string& s) {
  return s.empty() ? "-" : hex(reinterpret_cast<const uint8_t*>(s.data()), s.size());
}

uint64_t fnv(const Bytes& b) {
  uint64_t h = 14695981039346656037ull;
  for (uint8_t c : b) { h = (h ^ c) * 1099511628211ull; }
  return h;
}

template <typename T>
void put(Bytes* b, T x) {
  const auto* p = reinterpret_cast<const uint8_t*>(&x);
  b->insert(b->end(), p, p + sizeof(x));
}
template <typename C>
void putSized(Bytes* b, const C& x) {
  put(b, static_cast<uint64_t>(x.size()));
  b->insert(b->end(), x.begin(), x.end());
}
// a statement as write(BatchSendSession*, ...) in bin/hog/batchsend.C writes it
void putStatement(Bytes* b, const statement& s) {
  putSized(b, s.name);
  put(b, s.flags);
  putSized(b, s.fmtstr);
  putSized(b, s.file);
  put(b, s.line);
  put(b, s.id);
  putSized(b, s.type);
}

// gzip data, as a sender's gzwrite makes it, or zlib's other format
Bytes deflated(const Bytes& in, bool gzip) {
  z_stream z;
  std::memset(&z, 0, sizeof(z));
  if (deflateInit2_(&z, 6, Z_DEFLATED, gzip ? 15 + 16 : 15, 8, Z_DEFAULT_STRATEGY, ZLIB_VERSION, static_cast<int>(sizeof(z))) != Z_OK) {
    throw std::runtime_error("deflateInit2");
  }
  Bytes out(deflateBound(&z, in.size()) + 64);
  z.next_in   = const_cast<uint8_t*>(in.data());
  z.avail_in  = static_cast<unsigned int>(in.size());
  z.next_out  = out.data();
  z.avail_out = static_cast<unsigned int>(out.size());
  const int rc = deflate(&z, Z_FINISH);
  out.resize(out.size() - z.avail_out);
  deflateEnd(&z);
  if (rc != Z_STREAM_END) {
    throw std::runtime_error("deflate");
  }
  return out;
}

// some bytes of a buffer: hex, with a run of 32 or more 00 or ff bytes as
// its length (zN, yN)
std::string bufferText(const uint8_t* p, size_t n) {
  if (n == 0) { return "-"; }
  const auto runAt = [&](size_t k) -> size_t {
    if (p[k] != 0 && p[k] != 0xff) { return 0; }
    size_t j = k;
    while (j < n && p[j] == p[k]) { ++j; }
    return j - k >= 32 ? j - k : 0;
  };
  std::string r;
  for (size_t i = 0; i < n; ) {
    size_t     len = runAt(i);
    const bool run = len != 0;
    if (!run) {
      for (len = 1; i + len < n && runAt(i + len) == 0; ++len) { }
    }
    r += (r.empty() ? "" : ".") + (run ? (p[i] == 0 ? "z" : "y") + std::to_string(len) : hex(p + i, len));
    i += len;
  }
  return r;
}

// what zlib inflates a frame to, a buffer of the receiver's megabyte at a
// time, until it has nothing more, refuses the data, or has passed 'most'
std::string buffersOf(const Bytes& frame, uint64_t most) {
  z_stream z;
  std::memset(&z, 0, sizeof(z));
  z.next_in  = const_cast<uint8_t*>(frame.data());
  z.avail_in = static_cast<unsigned int>(frame.size());
  if (inflateInit2_(&z, 15 | 32, ZLIB_VERSION, static_cast<int>(sizeof(z))) != Z_OK) {
    throw std::runtime_error("inflateInit2");
  }
  Bytes       out(1024 * 1024);
  std::string r;
  uint64_t    total = 0;
  for (bool more = true; more; ) {
    z.next_out  = out.data();
    z.avail_out = static_cast<unsigned int>(out.size());
    int rc = 0;
    while (true) {
      rc = inflate(&z, Z_NO_FLUSH);
      if (rc == Z_STREAM_END && z.avail_in > 0) {
        rc = inflateReset(&z);
        if (rc >= 0 && z.avail_out > 0) { continue; }
      }
      break;
    }
    if (rc < 0 || rc == Z_NEED_DICT) { break; }
    const size_t n = out.size() - z.avail_out;
    // (nothing more from data that has not ended is data that stops short,
    //  which the receiver refuses as it does what zlib refuses)
    if (n == 0 && !(rc == Z_STREAM_END && z.avail_in == 0)) { break; }
    r += (r.empty() ? "" : ",") + bufferText(out.data(), n);
    total += n;
    more = n != 0 && total <= most;
  }
  inflateEnd(&z);
  return r.empty() ? "!" : r;
}

// what the receiver did with a session
struct Seen {
  size_t                          acks = 0;
  bool                            opened = false;
  uint32_t                        qos = 0, cm = 0;
  statements                      stmts;
  std::vector<Bytes>              handed;   // by the segment being read
  std::vector<std::vector<Bytes>> segments; // by each segment acknowledged
};

// a group that has every session ready (so that no type is decoded: the
// types here are any bytes), and keeps what it is handed
class Group : public hog::SessionGroup {
public:
  explicit Group(Seen* seen) : seen(seen) {}
  hog::ProcessTxnF appendStorageSession(const std::string&, hobbes::storage::PipeQOS qos, hobbes::storage::CommitMethod cm, const statements&) override {
    this->seen->opened = true;
    this->seen->qos    = static_cast<uint32_t>(qos);
    this->seen->cm     = static_cast<uint32_t>(cm);
    Seen* s = this->seen;
    return [s](hobbes::storage::Transaction& txn) { s->handed.emplace_back(txn.ptr(), txn.ptr() + txn.size()); };
  }
  bool hasSessionReadyFor(const statements& stmts) override { this->seen->stmts = stmts; return true; }
  hobbes::StoredSeries::StorageMode storageMode() const override { return hobbes::StoredSeries::Raw; }
private:
  Seen* seen;
};

// a peer that sends some bytes and counts the acknowledgements
class Peer : public hog::NetConnection {
public:
  Peer(Bytes data, Seen* seen) : data(std::move(data)), seen(seen) {}
  bool send(const void*, size_t) override {
    if (++this->seen->acks > 1) {
      this->seen->segments.push_back(this->seen->handed);
      this->seen->handed.clear();
    }
    return true;
  }
  bool sendFile(int) override { return false; }
  bool receive(void* dst, size_t size) override {
    if (size > this->data.size() - this->pos) { errno = 0; return false; }
    std::memcpy(dst, this->data.data() + this->pos, size);
    this->pos += size;
    return true;
  }
  std::string remoteHost() override { return "test"; }
  int remotePort() override { return 0; }
private:
  Bytes  data;
  size_t pos = 0;
  Seen*  seen;
};

struct Maker {
  unsigned int rnd = 24680;
  size_t       inits = 0, initsRead = 0, segs = 0, segsRead = 0, handed = 0;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }
  Bytes bytes(size_t n) {
    Bytes b(n);
    for (auto& c : b) { c = static_cast<uint8_t>(next() & 0xff); }
    return b;
  }
  std::string name() {
    static const char* some[] = { "x", "_y1", "log", "transactions", "statements", "", "a b", "1a", "logs", "Statements", "a.b", "q-", "zz_9" };
    if (next() % 3 != 0) { return some[next() % 5 == 0 ? next() % 13 : next() % 2]; }
    std::string r;
    for (size_t i = 1 + next() % 6; i != 0; --i) { r.push_back("abcXYZ_019 ./\"-"[next() % (next() % 8 == 0 ? 15 : 10)]); }
    return r;
  }

  // a session read by hog, and a line for each of its frames that hog read
  void session(std::ostream& out, uint64_t limit, const Bytes& init, const std::vector<Bytes>& frames, const std::string& group = "g") {
    Seen  seen;
    Group g(&seen);
    Bytes data;
    putSized(&data, group);
    putSized(&data, init);
    for (const auto& f : frames) { putSized(&data, f); }
    hog::runRecvConnection(&g, std::make_unique<Peer>(std::move(data), &seen), "/nowhere/$GROUP/", limit);

    if (!hog::isValidGroupName(group) || group.size() > limit || init.size() > limit) {
      this->asRefused = this->asRefused && seen.acks == 0;
      return;
    }
    out << "init " << limit << " " << buffersOf(init, limit) << " ";
    ++this->inits;
    if (seen.acks == 0) { out << "refused\n"; return; }
    ++this->initsRead;
    Bytes written;
    for (const auto& s : seen.stmts) { putStatement(&written, s); }
    out << "ok " << (seen.opened ? std::to_string(seen.qos) + " " + std::to_string(seen.cm) : "- -") << " " << seen.stmts.size() << " " << fnv(written) << "\n";

    for (size_t i = 0; i < frames.size() && i < seen.acks && frames[i].size() <= limit; ++i) {
      out << "seg " << limit << " " << buffersOf(frames[i], limit) << " ";
      ++this->segs;
      if (i + 1 == seen.acks) { out << "refused\n"; break; }
      ++this->segsRead;
      Bytes       all;
      std::string lens;
      for (const auto& t : seen.segments[i]) {
        all.insert(all.end(), t.begin(), t.end());
        lens += (lens.empty() ? "" : ",") + std::to_string(t.size());
        ++this->handed;
      }
      out << "ok " << fnv(all) << " " << (lens.empty() ? "-" : lens) << "\n";
    }
  }
  bool asRefused = true;

  // a frame of the data, as it is, cut short, or with a member before or after
  Bytes frame(const Bytes& data) {
    Bytes f = deflated(data, next() % 4 != 0);
    switch (next() % 12) {
    case 0: f.resize(next() % (f.size() + 1)); break;
    case 1: f.resize(f.size() - 1 - next() % 8); break;
    case 2: { const Bytes g = deflated(bytes(next() % 20), true); f.insert(f.end(), g.begin(), g.end()); break; }
    case 3: { Bytes g = deflated(Bytes(), true); g.insert(g.end(), f.begin(), f.end()); f = g; break; }
    case 4: f[next() % f.size()] ^= static_cast<uint8_t>(1 + next() % 255); break;
    default: break;
    }
    return f;
  }
  uint64_t limitFor(size_t inflated) {
    switch (next() % 8) {
    case 0:  return inflated;
    case 1:  return inflated == 0 ? 0 : inflated - 1;
    case 2:  return 40 + next() % 200;
    case 3:  return 1024 * 1024 + next() % 3 - 1;
    default: return hog::defaultMaxSegmentBytes;
    }
  }
  // data with a length changed, or cut short
  void spoil(Bytes* data, const std::vector<size_t>& lengthsAt) {
    const unsigned int how = next() % 8;
    if (how == 0 && !data->empty()) {
      data->resize(next() % data->size());
    } else if (how < 4 && !lengthsAt.empty()) {
      const size_t at = lengthsAt[next() % lengthsAt.size()];
      uint64_t     n  = 0;
      std::memcpy(&n, data->data() + at, sizeof(n));
      const uint64_t to[] = { n + 1, n - 1, 0, uint64_t(1) << 63, ~uint64_t(0), n + 70000, data->size() - at - 8, data->size() - at - 7, uint64_t(1) << 32 };
      std::memcpy(data->data() + at, &to[next() % 9], sizeof(n));
    }
  }

  Bytes description(std::vector<size_t>* lengthsAt) {
    Bytes b;
    const unsigned int odd = next() % 10;
    put(&b, static_cast<uint32_t>(odd == 0 ? next() % 4 : next() % 2));
    put(&b, static_cast<uint32_t>(odd == 1 ? 1u << (next() % 32) : next() % 2));
    const size_t n = next() % 4;
    lengthsAt->push_back(b.size());
    put(&b, static_cast<uint64_t>(n));
    for (size_t i = 0; i < n; ++i) {
      statement s;
      s.name   = name();
      s.flags  = next();
      s.fmtstr = std::string(next() % 3 == 0 ? 200 + next() % 100 : next() % 4, 'f');
      s.file   = std::string(next() % 4, '/');
      s.line   = next();
      s.id     = next() % 5;
      s.type   = bytes(next() % 9);
      lengthsAt->push_back(b.size());
      putStatement(&b, s);
    }
    return b;
  }
  Bytes transactions(std::vector<size_t>* lengthsAt, bool large) {
    static const size_t sizes[] = { 70000, 65536, 131073, 1024 * 1024 - 8, 1024 * 1024 - 12, 1024 * 1024 - 3, 2 * 1024 * 1024 + 5, 1500000 };
    Bytes b;
    for (size_t i = next() % (large ? 4 : 6); i != 0; --i) {
      lengthsAt->push_back(b.size());
      if (large && next() % 2 == 0) {
        putSized(&b, Bytes(sizes[next() % 8] + next() % 3, 0xff));
      } else if (next() % 3 == 0) {
        putSized(&b, Bytes(next() % 400)); // (zero bytes, which a frame under a small limit can hold)
      } else {
        putSized(&b, bytes(next() % 4 == 0 ? 0 : next() % 40));
      }
    }
    return b;
  }
};

} // namespace

TEST(LeanHogSegment, Written) {
  const char* path = std::getenv("HOBBES_LEAN_HOGSEGMENT");
  if (path == nullptr || *path == '\0') {
    return;
  }
  std::ofstream out(path);
  EXPECT_TRUE(static_cast<bool>(out));

  // (opening a session is noted in hog's stat file, here one of its own)
  char statDir[] = "/tmp/hobbes-lean-hogsegment-XXXXXX";
  EXPECT_TRUE(mkdtemp(statDir) != nullptr);
  hog::StatFile::directory = statDir;

  Maker m;
  const Bytes none = { 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 }; // a description with no statements
  Bytes one;
  putSized(&one, Bytes{ 7, 0, 0, 0 });

  // names
  size_t names = 0;
  for (unsigned int i = 0; i < 1500; ++i, names += 2) {
    std::string n = m.name();
    if (i % 7 == 0) { n = std::string(1, static_cast<char>(i / 7)) + (i % 2 == 0 ? "" : n); }
    bool let = true;
    try { hog::checkStatementName(n); } catch (const std::runtime_error&) { let = false; }
    out << "name " << hexOr(n) << " " << (let ? 1 : 0) << "\n";
    static const char* dots[] = { ".", "..", "", "/", "a/..", "..a", "a.", "x/y", ".x" };
    const std::string g = i < 9 ? dots[i] : i % 5 == 0 ? std::string("a\0b", 3) + n : n;
    out << "group " << hexOr(g) << " " << (hog::isValidGroupName(g) ? 1 : 0) << "\n";
    if (i < 40) { m.session(out, hog::defaultMaxSegmentBytes, deflated(none, true), {}, g); }
  }

  // descriptions of sessions, each followed by a segment of one transaction
  for (unsigned int i = 0; i < 4000; ++i) {
    std::vector<size_t> lengthsAt;
    Bytes d = m.description(&lengthsAt);
    m.spoil(&d, lengthsAt);
    m.session(out, m.limitFor(d.size()), m.frame(d), { deflated(one, true) });
  }

  // segments: three to a session, read until one is refused
  for (unsigned int i = 0; i < 3000; ++i) {
    std::vector<Bytes> frames;
    size_t             most = 0;
    for (unsigned int k = 0; k < 3; ++k) {
      std::vector<size_t> lengthsAt;
      Bytes t = m.transactions(&lengthsAt, i % 40 == 0);
      m.spoil(&t, lengthsAt);
      most = std::max(most, t.size());
      frames.push_back(m.frame(t));
    }
    // (the description has to be read too: it takes 16 bytes, in a frame of 36)
    m.session(out, std::max<uint64_t>(m.limitFor(most), 40), deflated(none, true), frames);
  }
  // data that zlib wants a dictionary for, data that stops after its header, and a frame of nothing
  m.session(out, 1000, deflated(none, true), { Bytes{ 0x78, 0xbb, 0, 0, 0, 1, 0 }, Bytes{ 0x1f, 0x8b, 8, 0, 0, 0, 0, 0, 0, 3 }, Bytes() });
  m.session(out, 1000, deflated(none, true), { Bytes{ 0x1f, 0x8b, 8, 0, 0, 0, 0, 0, 0, 3 }, Bytes(), deflated(one, true) });

  std::filesystem::remove_all(statDir);
  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
  EXPECT_TRUE(m.asRefused);
  EXPECT_TRUE(names == 3000);
  EXPECT_TRUE(m.inits > 6000 && m.initsRead > 3000);
  EXPECT_TRUE(m.segs > 5000 && m.segsRead > 2500 && m.handed > 3000);
}
