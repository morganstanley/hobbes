/*
 * The group LeanNetFrame: has the model of scanRequestFrame
 * (lean/HobbesCore/NetFrame.lean) checked against the one in
 * lib/hobbes/ipc/net.C.
 *
 * With HOBBES_LEAN_NETFRAME naming a file, it makes requests of each of the
 * three commands with fields of various lengths, and for each of them, each
 * of its prefixes, the request with bytes after it, and copies with a byte
 * or a length changed, writes a line
 *
 *   HEX need WANT
 *   HEX whole LENGTH
 *   HEX invalid
 *
 * and, for what the cursor of processNetREPLRequest reads from the same
 * buffer taken as a frame (readRequestFields, which reads the fields and
 * does nothing with them), a line
 *
 *   cursor HEX read CMD EID END AT LENGTH ...
 *   cursor HEX refused FIELDS
 *
 * with where each field that starts with a length is and how long, and where
 * the cursor stopped; or how many fields it read before one was short.
 *
 * It then writes what claimedLengthStep (include/hobbes/net.H) says for some
 * sizes of value, counts read and counts claimed:
 *
 *   step SIZE HAVE CLAIMED STEP
 *
 * And it has hog's receiveIntoBuffer (bin/hog/netconnection.C) read frames from
 * a peer that sends some or all of what it claims, and writes the size that the
 * buffer had at each read of the frame's body, or that its length was refused:
 *
 *   frame LIMIT CLAIMED SENT SIZE...
 *   frame LIMIT CLAIMED SENT refused
 *
 * 'difftest --netframe' has the model scan each buffer, has the model's cursor
 * read each, take each step and read each frame, and compares.
 */
#include <hobbes/hobbes.H>
#include <hobbes/net.H>
#include "test.H"
#include "../../bin/hog/netconnection.H"

#include <algorithm>
#include <cerrno>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <stdexcept>
#include <string>
#include <vector>

namespace hobbes {
// (in lib/hobbes/ipc/net.C, and in no header)
int scanNetREPLRequestFrame(const char*, size_t, size_t*, size_t*);
bool readNetREPLRequestFields(const char*, size_t, uint8_t*, uint32_t*, size_t[3], size_t[3], size_t*, size_t*);
}

namespace {

std::string hex(const std::string& s) {
  static const char* ds = "0123456789abcdef";
  std::string r;
  r.reserve(s.size() * 2);
  for (char c : s) {
    const auto b = static_cast<unsigned char>(c);
    r.push_back(ds[b >> 4]);
    r.push_back(ds[b & 0x0f]);
  }
  return r;
}

struct Maker {
  unsigned int rnd = 97531;
  size_t       lines = 0;
  size_t       cursorRead = 0;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }

  void sized(std::string* b, size_t len) {
    b->append(reinterpret_cast<const char*>(&len), sizeof(len));
    for (size_t i = 0; i < len; ++i) {
      b->push_back(static_cast<char>(next() & 0xff));
    }
  }

  // a request of the command, and where its length fields are
  std::string request(unsigned int cmd, std::vector<size_t>* lengthsAt) {
    std::string b;
    b.push_back(static_cast<char>(cmd));
    const uint32_t eid = next();
    b.append(reinterpret_cast<const char*>(&eid), sizeof(eid));
    const unsigned int fields = cmd == 0 ? 3 : cmd == 1 ? 2 : 0;
    for (unsigned int i = 0; i < fields; ++i) {
      lengthsAt->push_back(b.size());
      sized(&b, next() % 4 == 0 ? 0 : next() % 12);
    }
    return b;
  }

  void line(std::ostream& out, const std::string& b) {
    size_t frameLen = 0;
    size_t want     = 0;
    out << hex(b) << " ";
    switch (hobbes::scanNetREPLRequestFrame(b.data(), b.size(), &frameLen, &want)) {
    case 0:  out << "need " << want << "\n"; break;
    case 1:  out << "whole " << frameLen << "\n"; break;
    default: out << "invalid\n"; break;
    }
    ++this->lines;

    uint8_t  cmd = 0;
    uint32_t eid = 0;
    size_t   at[3] = {0, 0, 0};
    size_t   len[3] = {0, 0, 0};
    size_t   fields = 0;
    size_t   end = 0;
    out << "cursor " << hex(b) << " ";
    if (hobbes::readNetREPLRequestFields(b.data(), b.size(), &cmd, &eid, at, len, &fields, &end)) {
      out << "read " << static_cast<unsigned int>(cmd) << " " << eid << " " << end;
      // the fields after the command and the eid
      for (size_t i = 0; i + 2 < fields && i < 3; ++i) {
        out << " " << at[i] << " " << len[i];
      }
      out << "\n";
      ++this->cursorRead;
    } else {
      out << "refused " << fields << "\n";
    }
  }
};

// a peer that claims a frame of one length and sends 'sent' bytes of it, and
// that notes how large the buffer it is read into was at each read
class ClaimingPeer : public hog::NetConnection {
public:
  ClaimingPeer(uint64_t claimed, size_t sent, const std::vector<uint8_t>* into) : claimed(claimed), left(sent), into(into) {}

  bool send(const void*, size_t) override { return false; }
  bool sendFile(int) override { return false; }
  bool receive(void* dst, size_t size) override {
    if (!this->toldLength) {
      this->toldLength = true;
      if (size != sizeof(this->claimed)) {
        return false;
      }
      std::memcpy(dst, &this->claimed, size);
      return true;
    }
    this->sizes.push_back(this->into->size());
    // each read is of all the room that was just made
    this->fills = this->fills && static_cast<uint8_t*>(dst) + size == this->into->data() + this->into->size();
    if (size > this->left) {
      errno = 0;
      return false;
    }
    std::memset(dst, 1, size);
    this->left -= size;
    return true;
  }
  std::string remoteHost() override { return "test"; }
  int remotePort() override { return 0; }

  std::vector<size_t> sizes;
  bool                fills = true;
private:
  uint64_t                    claimed;
  size_t                      left;
  const std::vector<uint8_t>* into;
  bool                        toldLength = false;
};

// one frame read by hog, as a line; false if it was not read as it should be
bool frameLine(std::ostream& out, uint64_t limit, uint64_t claimed, size_t sent) {
  std::vector<uint8_t> buffer(7); // (what it held before is not kept)
  ClaimingPeer peer(claimed, sent, &buffer);
  bool read = true;
  try {
    hog::receiveIntoBuffer(peer, &buffer, limit);
  } catch (const std::runtime_error&) {
    read = false;
  }
  out << "frame " << limit << " " << claimed << " " << sent;
  if (claimed > limit && !read && peer.sizes.empty()) {
    out << " refused";
  }
  for (size_t s : peer.sizes) {
    out << " " << s;
  }
  out << "\n";
  return peer.fills && read == (claimed <= limit && claimed <= sent) && (!read || buffer.size() == claimed);
}

} // namespace

TEST(LeanNetFrame, Written) {
  const char* path = std::getenv("HOBBES_LEAN_NETFRAME");
  if (path == nullptr || *path == '\0') {
    return;
  }
  std::ofstream out(path);
  EXPECT_TRUE(static_cast<bool>(out));

  Maker m;
  m.line(out, "");
  for (unsigned int i = 0; i < 400; ++i) {
    std::vector<size_t> lengthsAt;
    const std::string b = m.request(i % 3, &lengthsAt);

    // the request, each of its prefixes, and the request with more after it
    for (size_t n = 0; n <= b.size(); ++n) {
      m.line(out, b.substr(0, n));
    }
    std::vector<size_t> ignored;
    m.line(out, b + m.request(m.next() % 3, &ignored));
    m.line(out, b + std::string(1 + m.next() % 9, static_cast<char>(m.next() & 0xff)));

    // a byte changed (which may be the command, or part of a length)
    for (unsigned int k = 0; k < 12; ++k) {
      std::string c = b;
      c[m.next() % c.size()] = static_cast<char>(m.next() & 0xff);
      m.line(out, c);
    }
    // a length changed: to a little more or less, and to as much as it can say
    for (size_t at : lengthsAt) {
      size_t was = 0;
      std::memcpy(&was, &b[at], sizeof(was));
      // what is left of the request after this length, which is as much as
      // the length can be and the field still be in the buffer
      const size_t left = b.size() - at - sizeof(size_t);
      for (size_t len : { was + 1, was - 1, left, left + 1, left - 1, size_t(1) << 31, (size_t(1) << 32) + was, (size_t(1) << 63) + was, static_cast<size_t>(-1) - was, size_t(0), size_t(1), size_t(m.next() % 40), size_t(1) << 32, static_cast<size_t>(-1), static_cast<size_t>(-1) - 7, size_t(1) << 63 }) {
        std::string c = b;
        std::memcpy(&c[at], &len, sizeof(len));
        m.line(out, c);
        m.line(out, c.substr(0, at + sizeof(len)));
      }
    }
  }
  // a first byte of every value
  for (unsigned int c = 0; c < 256; ++c) {
    m.line(out, std::string(1, static_cast<char>(c)));
    m.line(out, std::string(1, static_cast<char>(c)) + std::string(40, '\0'));
  }

  // how much room recvSized makes at a time for a length it was told
  struct Odd { char bs[3]; };
  struct Big { char bs[100000]; };
  for (unsigned int i = 0; i < 2000; ++i) {
    size_t n = m.next();
    switch (m.next() % 4) {
    case 0: n = n % 50; break;
    case 1: n = n * 977; break;
    case 2: n = (static_cast<size_t>(1) << (m.next() % 64)) + n; break;
    default: break;
    }
    const size_t have = m.next() % 3 == 0 ? 0 : (n == 0 ? 0 : (static_cast<size_t>(m.next()) * m.next()) % n);
    out << "step 1 " << have << " " << n << " " << hobbes::net::claimedLengthStep<char>(have, n) << "\n";
    out << "step 3 " << have << " " << n << " " << hobbes::net::claimedLengthStep<Odd>(have, n) << "\n";
    out << "step 8 " << have << " " << n << " " << hobbes::net::claimedLengthStep<double>(have, n) << "\n";
    out << "step 100000 " << have << " " << n << " " << hobbes::net::claimedLengthStep<Big>(have, n) << "\n";
  }

  // what hog makes of a frame: lengths near nothing, near a multiple of a step
  // and as large as they come, with none, some or all of the bytes behind them
  const uint64_t stepBytes = hobbes::net::maxClaimedLengthStepBytes;
  bool framesRead = true;
  for (unsigned int i = 0; i < 2000; ++i) {
    uint64_t claimed = 0;
    switch (m.next() % 4) {
    case 0:  claimed = m.next() % 50; break;
    case 1:  claimed = (1 + m.next() % 4) * stepBytes + m.next() % 3 - 1; break;
    case 2:  claimed = (static_cast<uint64_t>(1) << (m.next() % 64)) + m.next(); break;
    default: claimed = static_cast<uint64_t>(m.next()) * 8; break;
    }
    const uint64_t some = m.next() % 3 == 0 ? (m.next() % 5) * stepBytes : static_cast<uint64_t>(m.next()) * 8;
    const size_t   sent = static_cast<size_t>(m.next() % 4 == 0 ? 0 : m.next() % 2 == 0 ? std::min(claimed, 5 * stepBytes) : std::min(claimed, some));
    // (a limit at the length, one below it, hog's own, or none to speak of)
    const uint64_t limits[] = { claimed, claimed == 0 ? 0 : claimed - 1, hog::defaultMaxSegmentBytes, static_cast<uint64_t>(-1) };
    framesRead = frameLine(out, limits[m.next() % 4], claimed, sent) && framesRead;
  }
  EXPECT_TRUE(framesRead);
  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
  EXPECT_TRUE(m.lines > 20000);
  EXPECT_TRUE(m.cursorRead > 4000);
}
