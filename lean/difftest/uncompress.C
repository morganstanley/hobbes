/*
 * The group LeanUncompress: has the model of what 'decompress' does with an
 * array of bytes (lean/HobbesCore/Uncompress.lean) checked against
 * uncompressBytes (eval/funcdefs.C).
 *
 * With HOBBES_LEAN_UNCOMPRESS naming a file, it writes there
 *
 *   u CAP HEX TAKEN ROOM RC ZHEX SIZE OUTHEX
 *
 * for an array HEX given to uncompressBytes with maxDecompressBytes() at
 * CAP: the size of the array it gave and the bytes in it. TAKEN and ROOM
 * are what uncompressLength made of the array, and RC and ZHEX what zlib's
 * 'uncompress' answered here for the bytes after the first TAKEN and room
 * of ROOM bytes, and the bytes it wrote ('-' for RC when it was not asked,
 * the length being absent or more than this file makes room for).
 *
 * The arrays are what compressBytes made of some arrays: whole, under
 * limits at and either side of the length, with the length before the
 * compressed bytes changed (to nothing, to one less and one more, to far
 * more, to the limit and just past it, and written in more bytes than it
 * needs), with the compressed bytes cut short, changed a byte at a time
 * and followed by other bytes, and arrays made at random.
 *
 * 'difftest --uncompress' has the model read each array, with zlib's answer
 * as recorded for its 'inflate', and compares.
 */
#include <hobbes/hobbes.H>
#include "test.H"

#include <zlib.h>

#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <limits>
#include <string>
#include <vector>

namespace hobbes {
// (in eval/funcdefs.C, behind the bindings 'compress' and 'decompress')
uint8_t compressLength(size_t len, uint8_t slen[9]);
uint8_t uncompressLength(const uint8_t* data, size_t size, size_t* len);
const array<uint8_t>* compressBytes(const array<uint8_t>*);
const array<uint8_t>* uncompressBytes(const array<uint8_t>*);
}

using namespace hobbes;

namespace {

using bytes = std::vector<uint8_t>;

// the most room this file has zlib fill
const size_t maxRoom = size_t(1) << 22;

std::string hex(const uint8_t* bs, size_t n) {
  static const char* ds = "0123456789abcdef";
  if (n == 0) {
    return "-";
  }
  std::string r;
  r.reserve(2 * n);
  for (size_t i = 0; i < n; ++i) {
    r.push_back(ds[bs[i] >> 4]);
    r.push_back(ds[bs[i] & 0x0f]);
  }
  return r;
}
std::string hex(const bytes& bs) { return hex(bs.data(), bs.size()); }

bytes concat(const bytes& a, const bytes& b) {
  bytes r = a;
  r.insert(r.end(), b.begin(), b.end());
  return r;
}

bytes lengthBytes(size_t len) {
  uint8_t slen[9];
  const uint8_t n = compressLength(len, slen);
  return bytes(slen, slen + n);
}

// a length written in nine bytes, whether or not it needs them
bytes longLengthBytes(uint64_t len) {
  bytes r(9, 3);
  memcpy(&r[1], &len, sizeof(len));
  return r;
}

struct Writer {
  std::ofstream out;
  uint64_t      rnd = 86420;
  size_t        count = 0;

  uint64_t next() {
    this->rnd = this->rnd * 6364136223846793005ull + 1442695040888963407ull;
    return this->rnd >> 17;
  }

  bytes random(size_t n) {
    bytes r(n);
    for (auto& b : r) { b = static_cast<uint8_t>(next()); }
    return r;
  }

  void read(size_t cap, const bytes& bs) {
    this->out << "u " << cap << " " << hex(bs) << " ";

    // zlib's own answer for what follows the length
    size_t len = 0;
    const uint8_t taken = bs.empty() ? uint8_t(0) : uncompressLength(bs.data(), bs.size(), &len);
    this->out << static_cast<unsigned int>(taken) << " " << len << " ";
    if (taken == 0 || len > maxRoom) {
      this->out << "- -";
    } else {
      bytes  room(len == 0 ? 1 : len);
      uLongf wrote = static_cast<uLongf>(len);
      const int rc = uncompress(room.data(), &wrote, bs.data() + taken, static_cast<uLong>(bs.size() - taken));
      this->out << rc << " " << (rc == Z_OK ? hex(room.data(), static_cast<size_t>(wrote)) : std::string("-"));
    }

    // (an array of exactly the size, so that a read past it is a read outside what was asked for)
    array<uint8_t>* a = makeArray<uint8_t>(bs.size());
    if (!bs.empty()) {
      memcpy(a->data, bs.data(), bs.size());
    }
    const size_t saved = maxDecompressBytes();
    setMaxDecompressBytes(cap);
    const array<uint8_t>* r = uncompressBytes(a);
    setMaxDecompressBytes(saved);
    this->out << " " << r->size << " " << hex(r->data, static_cast<size_t>(r->size)) << "\n";

    if (++this->count % 64 == 0) {
      resetMemoryPool();
    }
  }

  // an array and everything made of what compressBytes made of it
  void original(const bytes& bs, bool everyByte) {
    const size_t dflt = maxDecompressBytes();
    const size_t n = bs.size();

    array<uint8_t>* a = makeArray<uint8_t>(n);
    if (n != 0) {
      memcpy(a->data, bs.data(), n);
    }
    const array<uint8_t>* ca = compressBytes(a);
    const bytes c(ca->data, ca->data + ca->size);
    const bytes pfx = lengthBytes(n);
    const bytes z(c.begin() + static_cast<std::ptrdiff_t>(pfx.size()), c.end());

    // whole, under limits at and either side of the length
    for (size_t cap : { dflt, n, n + 1, n == 0 ? size_t(0) : n - 1, size_t(0), std::numeric_limits<size_t>::max() }) {
      read(cap, c);
    }

    // with the length changed
    for (size_t claim : { size_t(0), n == 0 ? size_t(0) : n - 1, n + 1, n + 2, n / 2, n + 1000, 2 * n + 70, n + 20000 }) {
      read(dflt, concat(lengthBytes(claim), z));
      read(claim, concat(lengthBytes(claim), z));
      read(claim == 0 ? 0 : claim - 1, concat(lengthBytes(claim), z));
      read(dflt, concat(longLengthBytes(claim), z));
    }
    // (lengths far more than is there, refused before any room is made)
    for (uint64_t claim : { uint64_t(dflt) + 1, uint64_t(1) << 40, (uint64_t(1) << 63) - 1 }) {
      read(dflt, concat(lengthBytes(claim), z));
      read(n + 5, concat(longLengthBytes(claim), z));
    }
    // (lengths past LONG_MAX, refused whatever the limit)
    for (uint64_t claim : { uint64_t(1) << 63, (uint64_t(1) << 63) + n, ~uint64_t(0) }) {
      read(std::numeric_limits<size_t>::max(), concat(longLengthBytes(claim), z));
      read(dflt, concat(longLengthBytes(claim), z));
    }
    // at a limit and just past it
    for (size_t lim : { n + 5, n + 64 }) {
      read(lim, concat(lengthBytes(lim), z));
      read(lim, concat(lengthBytes(lim + 1), z));
      read(lim, concat(lengthBytes(lim - 1), z));
    }

    // the length cut short
    for (size_t k = 0; k <= pfx.size(); ++k) {
      read(dflt, bytes(c.begin(), c.begin() + static_cast<std::ptrdiff_t>(k)));
    }
    for (size_t k = 0; k < 9; ++k) {
      const bytes l = longLengthBytes(n);
      read(dflt, bytes(l.begin(), l.begin() + static_cast<std::ptrdiff_t>(k)));
    }

    // the compressed bytes cut short, changed, and followed by others
    const size_t step = everyByte ? 1 : 1 + z.size() / 24;
    for (size_t k = 0; k < z.size(); k += step) {
      read(dflt, bytes(c.begin(), c.begin() + static_cast<std::ptrdiff_t>(pfx.size() + k)));
      bytes m = c;
      m[pfx.size() + k] = static_cast<uint8_t>(m[pfx.size() + k] ^ (1u << (next() % 8)));
      read(dflt, m);
      m[pfx.size() + k] = static_cast<uint8_t>(next());
      read(n + 3, m);
    }
    for (size_t k = 1; k <= 3; ++k) {
      read(dflt, concat(c, random(k)));
      read(n, concat(c, random(4 * k)));
    }
  }
};

} // namespace

TEST(LeanUncompress, Read) {
  const char* path = std::getenv("HOBBES_LEAN_UNCOMPRESS");
  if (path == nullptr || *path == '\0') {
    return;
  }
  Writer w;
  w.out.open(path);
  EXPECT_TRUE(static_cast<bool>(w.out));

  // arrays of one byte over, of text, and made at random, of lengths either
  // side of where the length before them needs one more byte
  for (size_t n : { size_t(0), size_t(1), size_t(2), size_t(3), size_t(10), size_t(62), size_t(63), size_t(64),
                    size_t(65), size_t(200), size_t(1000) }) {
    w.original(bytes(n, 'a'), true);
    w.original(w.random(n), n <= 65);
    bytes text(n);
    for (size_t i = 0; i < n; ++i) { text[i] = static_cast<uint8_t>("the quick brown fox "[(i + i / 7) % 20]); }
    w.original(text, n <= 65);
  }
  for (size_t n : { size_t(0x3fff), size_t(0x4000) }) {
    w.original(bytes(n, 0), false);
  }
  for (unsigned int i = 0; i < 40; ++i) {
    bytes bs = w.random(1 + w.next() % 40);
    for (size_t k = 0; k < bs.size(); ++k) { bs[k] = static_cast<uint8_t>(bs[k] % (1 + i % 5)); }
    w.original(bs, true);
  }

  // arrays made at random, with every first byte
  const size_t dflt = maxDecompressBytes();
  for (unsigned int first = 0; first < 256; ++first) {
    for (size_t n = 1; n <= 12; n += (first % 4 == 3 ? 1 : 2)) {
      bytes bs = w.random(n);
      bs[0] = static_cast<uint8_t>(first);
      // (a first byte that calls for a long length gets a small one, so that not all are refused)
      if (first % 4 != 0 && n >= 4) {
        bs[2] = 0; bs[3] = 0;
        for (size_t k = 4; k < n && k < 9; ++k) { bs[k] = 0; }
      }
      w.read(dflt, bs);
      w.read(8, bs);
    }
  }
  w.read(dflt, bytes());
  w.read(0, bytes());

  w.out.flush();
  EXPECT_TRUE(static_cast<bool>(w.out));
  resetMemoryPool();
}
