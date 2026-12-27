/*
 * The group LeanRangeCut: has the model's cutting of ranges of characters
 * (lean/HobbesCore/RangeCut.lean) checked against
 * range_map::disjointRanges (include/hobbes/util/rmap.H), which the subset
 * construction for regular expressions uses to find the ranges to follow.
 *
 * With HOBBES_LEAN_RANGECUT naming a file, it makes pairs of lists of
 * ranges of bytes at random, each list in order and apart, with ends that
 * meet, cross and coincide and with the first and last byte among them,
 * and writes a line for each pair,
 *
 *   LO-HI LO-HI ... | LO-HI ... | LO-HI ...
 *
 * with the first list, the second, and what disjointRanges made of them.
 *
 * Then it makes maps by merging ranges into an empty one with mergeRange,
 * each merge adding a number of its own to the values over its range, and
 * writes a line for each map,
 *
 *   M LO-HI+N LO-HI+N ... | LO-HI=V LO-HI=V ...
 *
 * with the merges in turn and the map they left.
 *
 * 'difftest --rangecut' has the model cut the same lists and make the same
 * merges, and compares.
 */
#include <cassert> // (rmap.H uses assert and does not include this)
#include <hobbes/util/rmap.H>
#include "test.H"

#include <cstdint>
#include <cstdlib>
#include <fstream>
#include <string>
#include <vector>

namespace {

// as char_range_ord in lib/hobbes/lang/pat/regex.C
struct ByteOrd {
  static bool    lt(uint8_t a, uint8_t b) { return a < b; }
  static uint8_t pred(uint8_t x) { return x - 1; }
  static uint8_t succ(uint8_t x) { return x + 1; }
};
using RM = hobbes::range_map<uint8_t, int, ByteOrd>;

struct Maker {
  unsigned int rnd = 97531;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }

  // ranges in order and apart, within lo..hi
  RM::ranges make(unsigned int lo, unsigned int hi) {
    RM::ranges r;
    unsigned int at = lo + next() % 3;
    for (unsigned int n = next() % 6; n > 0 && at <= hi; --n) {
      unsigned int e = at + (next() % 3 == 0 ? 0 : next() % 5);
      if (e > hi) {
        e = hi;
      }
      r.push_back(RM::range(static_cast<uint8_t>(at), static_cast<uint8_t>(e)));
      at = e + 1 + next() % 3;
    }
    return r;
  }
};

void write(std::ostream& out, const RM::ranges& rs) {
  for (const auto& r : rs) {
    out << " " << static_cast<unsigned int>(r.first) << "-" << static_cast<unsigned int>(r.second);
  }
}

}

TEST(LeanRangeCut, Written) {
  const char* path = std::getenv("HOBBES_LEAN_RANGECUT");
  if (path == nullptr) {
    return;
  }
  std::ofstream out(path);
  EXPECT_TRUE(static_cast<bool>(out));

  Maker m;
  size_t pieces = 0;
  for (unsigned int i = 0; i < 20000; ++i) {
    // most in a short stretch of bytes so that ends meet often, some at the
    // first bytes and some at the last
    unsigned int lo = 0, hi = 255;
    switch (i % 4) {
    case 0:  lo = 0;   hi = 14;  break;
    case 1:  lo = 241; hi = 255; break;
    case 2:  lo = 100; hi = 114; break;
    default: break;
    }
    const RM::ranges ls = m.make(lo, hi);
    const RM::ranges rs = m.make(lo, hi);

    RM map;
    for (const auto& r : ls) {
      map.insert(r, 0);
    }
    const RM::ranges cut = map.disjointRanges(rs);
    pieces += cut.size();

    write(out, ls);
    out << " |";
    write(out, rs);
    out << " |";
    write(out, cut);
    out << "\n";
  }

  size_t kept = 0;
  for (unsigned int i = 0; i < 10000; ++i) {
    unsigned int lo = 0, hi = 255;
    switch (i % 4) {
    case 0:  lo = 0;   hi = 14;  break;
    case 1:  lo = 241; hi = 255; break;
    case 2:  lo = 100; hi = 114; break;
    default: break;
    }
    RM map;
    out << "M";
    const unsigned int n = 1 + m.next() % 8;
    for (unsigned int k = 0; k < n; ++k) {
      const unsigned int a = lo + m.next() % (hi - lo + 1);
      unsigned int b = a + (m.next() % 3 == 0 ? 0 : m.next() % 6);
      if (b > hi) {
        b = hi;
      }
      const int add = 1 << k;
      map.mergeRange(static_cast<uint8_t>(a), static_cast<uint8_t>(b), [add](int& v) { v += add; });
      out << " " << a << "-" << b << "+" << add;
    }
    out << " |";
    for (const auto& rv : map.mapping()) {
      out << " " << static_cast<unsigned int>(rv.first.first) << "-" << static_cast<unsigned int>(rv.first.second)
          << "=" << rv.second;
      ++kept;
    }
    out << "\n";
  }
  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
  EXPECT_TRUE(pieces > 40000);
  EXPECT_TRUE(kept > 20000);
}
