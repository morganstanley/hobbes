/*
 * The group LeanUncompressLen: has the model's reading of the length that
 * 'compress' writes before what it compressed
 * (lean/HobbesCore/UncompressLen.lean) checked against uncompressLength and
 * compressLength (eval/funcdefs.C).
 *
 * With HOBBES_LEAN_UNCOMPRESSLEN naming a file, it writes there
 *
 *   c LENGTH HEX           what compressLength wrote for a length
 *   d HEX TAKEN LENGTH     what uncompressLength made of some bytes
 *
 * for lengths either side of where one more byte is needed and lengths made
 * at random, and for what was written for each: whole, cut short at every
 * length, with bytes after it, with one byte changed, and for every first
 * byte with bytes made at random after it. Each buffer is given to
 * uncompressLength in an allocation of exactly its size.
 *
 * 'difftest --uncompresslen' has the model write and read each, and compares.
 */
#include <hobbes/hobbes.H>
#include "test.H"

#include <cstdint>
#include <cstdlib>
#include <fstream>
#include <string>
#include <vector>

namespace hobbes {
// (in eval/funcdefs.C, behind the bindings 'compress' and 'decompress')
uint8_t compressLength(size_t len, uint8_t slen[9]);
uint8_t uncompressLength(const uint8_t* data, size_t size, size_t* len);
}

using namespace hobbes;

namespace {

using bytes = std::vector<uint8_t>;

std::string hex(const bytes& bs) {
  static const char* ds = "0123456789abcdef";
  if (bs.empty()) {
    return "-";
  }
  std::string r;
  for (uint8_t b : bs) {
    r.push_back(ds[b >> 4]);
    r.push_back(ds[b & 0x0f]);
  }
  return r;
}

struct Writer {
  std::ofstream out;
  uint64_t      rnd = 97531;

  uint64_t next() {
    this->rnd = this->rnd * 6364136223846793005ull + 1442695040888963407ull;
    return this->rnd >> 17;
  }

  void read(const bytes& bs) {
    // (a copy of exactly the size, so that a read past it is a read outside an allocation)
    bytes exact(bs.begin(), bs.end());
    exact.shrink_to_fit();
    size_t len = 0;
    const uint8_t taken = uncompressLength(exact.data(), exact.size(), &len);
    this->out << "d " << hex(bs) << " " << static_cast<unsigned int>(taken) << " " << len << "\n";
  }

  void length(size_t len) {
    uint8_t slen[9];
    const uint8_t n = compressLength(len, slen);
    const bytes bs(slen, slen + n);
    this->out << "c " << len << " " << hex(bs) << "\n";
    for (size_t k = 0; k <= bs.size(); ++k) {
      read(bytes(bs.begin(), bs.begin() + static_cast<std::ptrdiff_t>(k)));
    }
    bytes more = bs;
    for (int k = 0; k < 3; ++k) {
      more.push_back(static_cast<uint8_t>(next()));
      read(more);
    }
    for (size_t k = 0; k < bs.size(); ++k) {
      bytes m = bs;
      m[k] = static_cast<uint8_t>(k == 0 ? m[k] + 1 + next() % 3 : next());
      read(m);
    }
  }
};

} // namespace

TEST(LeanUncompressLen, Written) {
  const char* path = std::getenv("HOBBES_LEAN_UNCOMPRESSLEN");
  if (path == nullptr || *path == '\0') {
    return;
  }
  Writer w;
  w.out.open(path);
  EXPECT_TRUE(static_cast<bool>(w.out));

  for (size_t edge : { size_t(0), size_t(0x3f), size_t(0x3fff), size_t(0x3fffffff), size_t(1) << 32,
                       size_t(1) << 62, size_t(1) << 63, ~size_t(0) }) {
    for (size_t d = 0; d < 4; ++d) {
      w.length(edge + d);
      w.length(edge - d);
    }
  }
  for (unsigned int i = 0; i < 1500; ++i) {
    w.length(w.next() >> (w.next() % 47));
  }
  for (unsigned int first = 0; first < 256; ++first) {
    for (size_t n = 1; n <= 12; ++n) {
      bytes bs(n, 0);
      for (auto& b : bs) { b = static_cast<uint8_t>(w.next()); }
      bs[0] = static_cast<uint8_t>(first);
      w.read(bs);
    }
  }
  w.read(bytes());

  w.out.flush();
  EXPECT_TRUE(static_cast<bool>(w.out));
}
