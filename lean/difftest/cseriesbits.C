/*
 * The group LeanCSeriesBits: has the model of how a reader of a compressed
 * series finds and reads its stored bits (lean/HobbesCore/CSeriesBits.lean)
 * checked against the readers themselves (include/hobbes/cfregion.H).
 *
 * With HOBBES_LEAN_CSERIESBITS naming a file, it writes there the bytes of
 * files with compressed series,
 *
 *   image ID HEX
 *
 * one written by fregion::cwriter (series of unit, of bool with a batch of
 * two segments, and of bytes) and one by compiled code (a series of long).
 * Then, for each file cut to CUT bytes with the eight bytes at AT set to V
 * (the first word written over itself where nothing is changed), what a
 * reader made of it:
 *
 *   case ID CUT AT V series ROOTPOS MOST = vals N ENDING
 *   case ID CUT AT V bits BATCH MODE = OUTCOME
 *   case ID CUT AT V writer ROOTPOS = OUTCOME
 *
 * 'series' is fregion::crseries<unit> made on the root word at ROOTPOS
 * (whatever the series there holds: its values take no bits, so it reads
 * only the nodes, the batches' counts and the first bits of each batch),
 * asked for up to MOST values: how many it gave and 'end', 'more' or the
 * refusal.
 *
 * 'bits' is a crbitstream reset on the batch at BATCH. OUTCOME is the
 * refusal, or 'ok VALUE PUT LIMIT READ HASH BITINDEX SEGEND' and then
 * 'PAST LEFT ACCEPTED,CAPACITY,...': the value after reset, the bits put and
 * the limit, and after it has read on (MODE 0: no further, 1: to half of the
 * bits put, 2: to 40 bits past the limit) the count of bits read, a hash of
 * them, its place, pastEnd, bitsLeft, and for some lengths whether
 * checkedArrayLength takes each and what arrayCapacity makes room for. In
 * MODE 3 it reads to half of the bits put, is told that there are no more
 * batches (finish) and reads 33000 bits more from its segments.
 *
 * 'writer' is cwbitstream::initFromRoot on the node that the word at
 * ROOTPOS names: 'fresh' where that node is empty (the writer is not
 * run then, as it would allocate a batch), the refusal, or 'ok NODE BATCH
 * SEGMENT SCRATCHMODEL HASH': where the node, the batch and the segment it
 * is left with are, by the file's own record of its mappings, what it
 * returns, and a hash of the segment's bits after it has cleared those past
 * the stored position. The file is read back after a writer has opened: the
 * outcome ends in ' stored' if a byte outside the bits of its segment is
 * changed (the model never says so).
 *
 * The words changed are the ones the readers follow: the root word, each
 * node's three words, each batch's fields and each segment's link, set to
 * nothing, to themselves and to each other, to places that just fit the file
 * and just do not, to unaligned places and to the largest numbers, and into
 * and across each page that the file's table does not have as data; the
 * position and the count of pending bits set to nothing, to the most a
 * segment holds and past it; single bytes of the first node and of each
 * batch; and words of the bits themselves.
 *
 * 'difftest --cseriesbits' has the model read the same files, and compares.
 */
#include <hobbes/hobbes.H>
#include <hobbes/cfregion.H>
#include "test.H"

#include <algorithm>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <set>
#include <sstream>
#include <string>
#include <vector>

#include <unistd.h>

using namespace hobbes;

namespace {

using bytes = std::vector<unsigned char>;
using nums  = std::set<uint64_t>;
const uint64_t top = ~uint64_t(0);
const uint64_t b32 = uint64_t(1) << 32, b63 = uint64_t(1) << 63;
const uint64_t fnv0 = 14695981039346656037ULL, fnvp = 1099511628211ULL;

void writeBytes(const std::string& path, const bytes& bs) {
  std::ofstream f(path, std::ios::binary | std::ios::trunc);
  f.write(reinterpret_cast<const char*>(bs.data()), static_cast<std::streamsize>(bs.size()));
}
bytes readBytes(const std::string& path) {
  std::ifstream f(path, std::ios::binary);
  return bytes(std::istreambuf_iterator<char>(f), std::istreambuf_iterator<char>());
}
uint64_t word(const bytes& bs, uint64_t at) { uint64_t v = 0; std::memcpy(&v, bs.data() + at, 8); return v; }

bool     has(const std::string& s, const std::string& p) { return s.find(p) != std::string::npos; }
uint64_t numAfter(const std::string& m, const std::string& key) {
  const size_t i = m.find(key);
  return i == std::string::npos ? 0 : std::strtoull(m.c_str() + i + key.size(), nullptr, 10);
}

// a refusal, with the numbers in its message
std::string refusal(const std::string& m) {
  std::ostringstream o;
  if      (has(m, "is not aligned"))          { o << "refused unaligned " << numAfter(m, " at offset "); }
  else if (has(m, "runs past the end of a"))  { o << "refused data " << numAfter(m, " at offset ") << " " << numAfter(m, " byte file ("); }
  else if (has(m, "links form a cycle"))      { o << "refused cycle"; }
  else if (has(m, "invalid write position"))  { o << "refused position"; }
  else if (has(m, "invalid encoder state"))   { o << "refused encoder"; }
  else if (has(m, "is not in the file's data")) { o << "refused notdata " << numAfter(m, " at offset "); }
  else if (has(m, "neither empty nor a batch")) { o << "refused node " << numAfter(m, " at offset "); }
  else                                        { o << "other " << m; }
  return o.str();
}

// where in its file something mapped is, by the file's record of its mappings
std::string place(fregion::imagefile* f, const void* p) {
  auto a = f->allocs.find(const_cast<char*>(reinterpret_cast<const char*>(p)));
  if (a == f->allocs.end()) { return "?"; }
  auto m = f->mappings.find(a->second.page);
  if (m == f->mappings.end()) { return "?"; }
  return std::to_string(m->second.base_page * f->page_size + static_cast<uint64_t>(reinterpret_cast<const char*>(p) - m->second.base));
}

// a series as its writer left it: its nodes, their batches, and each batch's segments
struct Series {
  uint64_t rootPos = 0, nullNode = 0;
  std::vector<uint64_t> nodes, batches;
  std::vector<std::vector<uint64_t>> segs;
};
Series seriesAt(const bytes& bs, uint64_t rootPos) {
  Series s;
  s.rootPos = rootPos;
  uint64_t n = word(bs, rootPos);
  for (; word(bs, n) != 0; n = word(bs, n + 16)) {
    s.nodes.push_back(n);
    s.batches.push_back(word(bs, n + 8));
    s.segs.emplace_back();
    for (uint64_t g = word(bs, s.batches.back() + 40); g != 0; g = word(bs, g + 4088)) { s.segs.back().push_back(g); }
  }
  s.nullNode = n;
  return s;
}

struct Out {
  std::ofstream out;
  std::string   scratch;
  size_t        cases = 0, unopened = 0;
  unsigned int  id = 0;

  fregion::binding unitSeries;
  nums             notData; // places in and across the pages of the current image that are not data
  const bytes*     base = nullptr;
  bytes            cur;
  uint64_t         cut = 0, at = 0, v = 0;

  void image(const bytes& bs) {
    ++this->id;
    this->base = &bs;
    static const char* ds = "0123456789abcdef";
    this->notData.clear();
    writeBytes(this->scratch, bs);
    if (fregion::imagefile* f = open(true)) {
      const uint64_t ps = f->page_size;
      for (uint64_t p = 0; p < f->pages.size(); ++p) {
        if (f->pages[p].type() == fregion::pagetype::data) { continue; }
        this->notData.insert(p * ps + 8);
        if (p > 0) { this->notData.insert({ p * ps, p * ps - 40, p * ps - 4088 }); }
        if (p + 1 < f->pages.size()) { this->notData.insert({ (p + 1) * ps - 8, (p + 1) * ps - 4096 }); }
      }
      fregion::closeFile(f);
    }
    this->out << "image " << this->id << " ";
    for (unsigned char c : bs) { this->out << ds[c >> 4] << ds[c & 0x0f]; }
    this->out << "\n";
  }
  // the file with one word changed, and cut
  bool change(uint64_t cat, uint64_t cv, uint64_t ccut = top) {
    if (cat > this->base->size() || this->base->size() - cat < 8) { return false; }
    this->at  = cat;
    this->v   = cv;
    this->cut = std::min<uint64_t>(ccut, this->base->size());
    this->cur = *this->base;
    std::memcpy(this->cur.data() + cat, &cv, 8);
    this->cur.resize(this->cut);
    writeBytes(this->scratch, this->cur);
    return true;
  }
  void unchanged() { change(0, word(*this->base, 0)); }

  fregion::imagefile* open(bool readonly) {
    try {
      return fregion::openFile(this->scratch, readonly);
    } catch (std::exception&) {
      ++this->unopened;
      return nullptr;
    }
  }
  void line(const std::string& what, const std::string& outcome) {
    ++this->cases;
    this->out << "case " << this->id << " " << this->cut << " " << this->at << " " << this->v << " " << what << " = " << outcome << "\n";
  }

  void series(uint64_t rootPos, size_t most) {
    fregion::imagefile* f = open(true);
    if (f == nullptr) { return; }
    size_t      n = 0;
    std::string ending = "more";
    try {
      fregion::binding b = this->unitSeries;
      b.offset = rootPos;
      fregion::crseries<unit> s(f, "u", b);
      for (; n < most; ++n) {
        unit x;
        if (!s.next(&x)) { ending = "end"; break; }
      }
    } catch (std::exception& ex) {
      ending = refusal(ex.what());
    }
    fregion::closeFile(f);
    line("series " + std::to_string(rootPos) + " " + std::to_string(most), "vals " + std::to_string(n) + " " + ending);
  }

  void bits(uint64_t ref, int mode) {
    fregion::imagefile* f = open(true);
    if (f == nullptr) { return; }
    std::ostringstream o;
    try {
      fregion::crbitstream r(f);
      r.reset(fregion::mapCBatch(f, ref));
      const uint64_t value = r.value, limit = r.bitLimit(), put = r.bitsPut;
      uint64_t h = fnv0;
      auto take = [&](uint64_t n) { for (uint64_t i = 0; i < n; ++i) { h = h * fnvp + (r.getbit() ? 2 : 1); } };
      take((mode == 0 ? 16 : (mode == 2 ? limit + 40 : std::max<uint64_t>(16, put / 2))) - 16);
      if (mode == 3) { r.finish(); take(33000); }
      o << "ok " << value << " " << put << " " << limit << " " << r.bitsRead << " " << h << " " << r.bitIndex << " " << r.segEnd;
      if (mode != 3) {
        const bool     past = r.pastEnd();
        const uint64_t left = r.bitsLeft();
        o << " " << (past ? 1 : 0) << " " << left << " ";
        std::string caps;
        for (uint64_t n : std::vector<uint64_t>{ 0, 1, left, left + 1, left + 2, 1000000, 1000001, (left + 1) * 49152, (left + 1) * 49152 + 1, b63, top }) {
          bool ok = true;
          try {
            r.checkedArrayLength(n);
          } catch (std::exception& ex) {
            if (!has(ex.what(), "Invalid compressed array element count")) { throw; }
            ok = false;
          }
          o << (ok ? '1' : '0');
          caps += "," + std::to_string(r.arrayCapacity(n));
        }
        o << caps;
      }
    } catch (std::exception& ex) {
      o.str("");
      o << refusal(ex.what());
    }
    fregion::closeFile(f);
    line("bits " + std::to_string(ref) + " " + std::to_string(mode), o.str());
  }

  void writer(uint64_t rootPos) {
    if (rootPos > this->cur.size() || this->cur.size() - rootPos < 8) { return; }
    const uint64_t root = word(this->cur, rootPos);
    fregion::imagefile* f = open(false);
    if (f == nullptr) { return; }
    std::ostringstream o;
    std::string        segPlace;
    try {
      const auto* n = reinterpret_cast<const uint64_t*>(fregion::mapFileDataInFile(f, root, 24, "compressed series node"));
      const bool fresh = n[0] == 0;
      fregion::unmapFileData(f, n, 24);
      if (fresh) {
        o << "fresh";
      } else {
        fregion::cwbitstream w(f);
        const uint64_t scratchModel = w.initFromRoot(root, 4);
        uint64_t h = fnv0;
        for (size_t i = 0; i < fregion::csegm::bitsLen; ++i) { h = h * fnvp + w.seg->bits[i] + 1; }
        segPlace = place(f, w.seg);
        o << "ok " << place(f, w.batchNode) << " " << place(f, w.buffer) << " " << segPlace << " " << scratchModel << " " << h;
      }
    } catch (std::exception& ex) {
      o.str("");
      o << refusal(ex.what());
    }
    fregion::closeFile(f);
    // a writer that has opened stored only into its segment's bits
    if (!segPlace.empty()) {
      const bytes    after  = readBytes(this->scratch);
      const uint64_t seg    = std::strtoull(segPlace.c_str(), nullptr, 10);
      bool           stored = after.size() != this->cur.size();
      for (uint64_t i = 0; !stored && i < after.size(); ++i) {
        stored = after[i] != this->cur[i] && !(i >= seg && i - seg < fregion::csegm::bitsLen);
      }
      if (stored) { o << " stored"; }
    }
    writeBytes(this->scratch, this->cur);
    line("writer " + std::to_string(rootPos), o.str());
  }

  void readers(const Series& s, const std::vector<int>& modes, const std::vector<uint64_t>& batches) {
    series(s.rootPos, 60);
    writer(s.rootPos);
    for (uint64_t b : batches) {
      for (int m : modes) { bits(b, m); }
    }
  }

  // a series read as it is, and with each word its readers follow changed in turn
  void hostile(const Series& s) {
    const bytes&   bs = *this->base;
    const uint64_t F  = bs.size();
    nums links = { 0, 1, 8, 4096, F - 4096, F - 4095, F - 4088, F - 48, F - 47, F - 24, F - 23, F - 8, F, F + 8, b32, b63, top, top - 7, top - 4095,
                   s.rootPos, s.nullNode, s.nodes[0] + 1, s.segs[0][0] + 4 };
    links.insert(s.nodes.begin(), s.nodes.end());
    links.insert(s.batches.begin(), s.batches.end());
    for (const auto& gs : s.segs) { links.insert(gs.begin(), gs.end()); }
    links.insert(this->notData.begin(), this->notData.end());

    unchanged();
    readers(s, { 0, 1, 2, 3 }, s.batches);
    for (uint64_t pos : nums{ 0, 8, s.nodes[0], F - 8, F - 7, F, b63, top }) { series(pos, 60); writer(pos); }
    for (uint64_t ref : nums{ 0, 4, 8, s.nodes[0], s.segs[0][0], F - 48, F - 40, F, b63, top - 7 }) { bits(ref, 2); }

    for (uint64_t l : links) { if (change(s.rootPos, l)) { readers(s, {}, {}); } }
    for (uint64_t t : nums{ 1, 2, top }) { if (change(s.nullNode, t)) { readers(s, {}, {}); } }
    for (size_t i = 0; i < s.nodes.size(); ++i) {
      const uint64_t n = s.nodes[i];
      for (uint64_t t : nums{ 0, 2, top }) { if (change(n, t)) { readers(s, {}, {}); } }
      for (uint64_t l : links) {
        if (change(n + 8, l))  { readers(s, {}, {}); }
        if (change(n + 16, l)) { readers(s, {}, {}); }
      }
      for (uint64_t k = 0; i == 0 && k < 24; ++k) { if (change(n + k, word(bs, n + k) ^ 0xff)) { readers(s, {}, {}); } }
    }
    for (size_t j = 0; j < s.batches.size(); ++j) {
      const uint64_t B = s.batches[j];
      const uint64_t roll = word(bs, B + 24) & (b32 - 1), bi = word(bs, B + 24) >> 32;
      for (uint64_t l : links) { if (change(B + 40, l)) { readers(s, { 0, 2, 3 }, { B }); } }
      for (uint64_t x : nums{ 0, 1, 7, 8, (bi - 1) & (b32 - 1), bi + 1, 32703, 32704, 32705, b32 - 1 }) {
        if (change(B + 24, roll | (x << 32))) { readers(s, { 0, 1, 2, 3 }, { B }); }
      }
      for (uint64_t x : nums{ 0, 1, 17, 32704, 32705, b32 - 1 }) {
        if (change(B + 24, x | (bi << 32))) { readers(s, { 0, 2 }, { B }); }
      }
      for (const auto& lh : std::vector<std::pair<uint64_t, uint64_t>>{ { 0, 65535 }, { 0, 32768 }, { 0, 32767 }, { 32767, 65535 }, { 32768, 65535 },
             { 16384, 49151 }, { 16384, 49152 }, { 16383, 49151 }, { 0, 65536 }, { 5, b32 - 1 } }) {
        if (change(B + 16, lh.first | (lh.second << 32))) { writer(s.rootPos); }
      }
      for (uint64_t c : nums{ 0, 1, word(bs, B + 32) + 1, b63, top }) { if (change(B + 32, c)) { series(s.rootPos, 60); bits(B, 1); } }
      for (uint64_t m : nums{ 0, F - 4, F - 3, F, top }) { if (change(B, m)) { series(s.rootPos, 60); } }
      for (uint64_t k = 0; k < 48; ++k) { if (change(B + k, word(bs, B + k) ^ 0xff)) { readers(s, { 1 }, { B }); } }
      for (uint64_t g : s.segs[j]) {
        for (uint64_t l : links) { if (change(g + 4088, l)) { readers(s, { 2, 3 }, { B }); } }
        for (uint64_t a : nums{ g, g + ((bi / 8) & ~uint64_t(7)), g + 4080 }) { if (change(a, top)) { writer(s.rootPos); bits(B, 2); } }
      }
    }
    // the file cut short, where it can still be opened
    nums cuts = { F - 4096, F - 8192, F / 2 / 4096 * 4096 };
    for (const auto& gs : s.segs) { cuts.insert(gs.back() / 4096 * 4096); cuts.insert(gs.back() / 4096 * 4096 + 4096); }
    for (uint64_t c : cuts) { if (change(0, word(bs, 0), c)) { readers(s, { 2 }, s.batches); } }
  }
};

} // namespace

TEST(LeanCSeriesBits, Written) {
  const char* path = std::getenv("HOBBES_LEAN_CSERIESBITS");
  if (path == nullptr || *path == '\0') {
    return;
  }
  Out w;
  w.out.open(path);
  EXPECT_TRUE(static_cast<bool>(w.out));
  w.scratch = std::string(path) + ".scratch";
  const std::string real = std::string(path) + ".real";

  // series written by fregion::cwriter: of values that take no bits, of
  // enough bits to fill a segment and go on to a second batch, and of bytes
  unlink(real.c_str());
  {
    fregion::cwriter f(real);
    auto& us = f.series<unit>("u", 7);
    for (int i = 0; i < 17; ++i) { us(unit()); }
    auto& fs = f.series<bool>("flags", 40000);
    unsigned int rnd = 13579;
    for (int i = 0; i < 52000; ++i) { rnd = rnd * 1103515245u + 12345u; fs(((rnd >> 16) & 1) != 0); }
    auto& cs = f.series<uint8_t>("bytes", 100);
    for (int i = 0; i < 250; ++i) { cs(static_cast<uint8_t>((i * i) % 37)); }
  }
  const bytes written = readBytes(real);
  std::vector<uint64_t> roots;
  {
    fregion::imagefile* f = fregion::openFile(real, true);
    w.unitSeries = f->bindings["u"];
    for (const char* name : { "u", "flags", "bytes" }) { roots.push_back(f->bindings[name].offset); }
    fregion::closeFile(f);
  }
  w.image(written);
  for (uint64_t r : roots) { w.hostile(seriesAt(written, r)); }

  // a series written by compiled code, as test/Storage.C writes one
  unlink(real.c_str());
  {
    hobbes::cc c;
    c.define("cdb", "writeFile(\"" + real + "\")::(UCModel long sm _)=>(file _ {xs:(cseq long sm 10)})");
    c.compileFn<void()>("cdb.xs <- initCSeq(cdb)")();
    c.compileFn<void(long)>("n", "cseqPut(cdb.xs, [7L*i | i <- [0L..n-1L]])")(25);
  }
  const bytes compiled = readBytes(real);
  uint64_t xs = 0;
  {
    fregion::imagefile* f = fregion::openFile(real, true);
    xs = f->bindings["xs"].offset;
    fregion::closeFile(f);
  }
  w.image(compiled);
  w.hostile(seriesAt(compiled, xs));

  unlink(real.c_str());
  unlink(w.scratch.c_str());
  w.out.flush();
  EXPECT_TRUE(static_cast<bool>(w.out));
  EXPECT_TRUE(w.cases > 5000);
}
