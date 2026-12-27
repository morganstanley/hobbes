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
 * It then writes what claimedLengthStep (include/hobbes/net.H) says for some
 * sizes of value, counts read and counts claimed:
 *
 *   step SIZE HAVE CLAIMED STEP
 *
 * 'difftest --netframe' has the model scan each buffer and take each step,
 * and compares.
 */
#include <hobbes/hobbes.H>
#include <hobbes/net.H>
#include "test.H"

#include <cstdlib>
#include <cstring>
#include <fstream>
#include <string>

namespace hobbes {
// (in lib/hobbes/ipc/net.C, and in no header)
int scanNetREPLRequestFrame(const char*, size_t, size_t*, size_t*);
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
  }
};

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
      for (size_t len : { size_t(0), size_t(1), size_t(m.next() % 40), size_t(1) << 32, static_cast<size_t>(-1), static_cast<size_t>(-1) - 7, size_t(1) << 63 }) {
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
  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
  EXPECT_TRUE(m.lines > 20000);
}
