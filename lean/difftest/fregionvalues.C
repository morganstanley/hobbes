/*
 * The group LeanFRegionValues: has the model's readers of the values stored
 * in a storage file (lean/HobbesCore/FRegionValues.lean) checked against the
 * readers themselves (include/hobbes/fregion.H, lib/hobbes/db/file.C).
 *
 * With HOBBES_LEAN_FREGIONVALUES naming a file, it writes there the bytes of
 * files that hobbes::writer and fregion::writer wrote,
 *
 *   image ID HEX
 *
 * one with arrays, arrays with a capacity and a value in it, and one with
 * series (and that one again with the counts of its batches set to nothing).
 * Then, for each file with one word of eight bytes changed (V written at AT;
 * the first word written over itself where nothing is changed), what a
 * reader made of it at a place:
 *
 *   case ID AT V value POS SIZE = OUTCOME         reader::unsafeLoad
 *   case ID AT V array POS ELEMENTSIZE = OUTCOME  reader::unsafeLoadArray
 *   case ID AT V sarray POS ELEMENTSIZE = OUTCOME mapStoredArray
 *   case ID AT V seq POS ELEMENTSIZE = OUTCOME    mapStoredSeq
 *   case ID AT V darray POS ELEMENTSIZE = OUTCOME reader::unsafeLoadDArray
 *   case ID AT V series POS ELEMENTSIZE BATCHSIZE = vals OFFSET*N ... ENDING
 *
 * The words changed are the ones the readers follow: the count of each array
 * and the capacity and length of each array with one, and for a series the
 * word that says where its first node is, each node's three words and each
 * batch's count. Each is set to nothing, to one, to one either side of what
 * it was, to what just fits the file and one past that, to the places of the
 * other nodes and batches and its own, and to the largest numbers. The
 * places asked for run from the start of the file to past its end and on to
 * the largest numbers.
 *
 * OUTCOME is 'ok OFFSET LENGTH', the range the reader left mapped (as the
 * file's own record of its mappings has it), or the refusal with the numbers
 * in its message: 'refused data OFFSET SIZE', 'refused count OFFSET
 * ELEMENTSIZE COUNT', 'refused capacity N', 'refused length N'. For a series
 * it is the batch each value read came out of, up to some number of values,
 * as runs of values from one batch, and then 'end', 'more', or the refusal
 * (also 'refused batchcount N' and 'refused cycle').
 *
 * It also writes what batchByteCount makes of some sizes,
 *
 *   batch ELEMENTSIZE BATCHSIZE = BYTES            (or 'refused batchsize')
 *
 * 'difftest --fregionvalues' has the model read the same files at the same
 * places, and compares.
 */
#include <hobbes/db/file.H>
#include <hobbes/fregion.H>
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
const uint64_t b32 = uint64_t(1) << 32, b61 = uint64_t(1) << 61, b63 = uint64_t(1) << 63;

void writeBytes(const std::string& path, const bytes& bs) {
  std::ofstream f(path, std::ios::binary | std::ios::trunc);
  f.write(reinterpret_cast<const char*>(bs.data()), static_cast<std::streamsize>(bs.size()));
}
bytes readBytes(const std::string& path) {
  std::ifstream f(path, std::ios::binary);
  return bytes(std::istreambuf_iterator<char>(f), std::istreambuf_iterator<char>());
}
uint64_t word(const bytes& bs, size_t at) { uint64_t v = 0; std::memcpy(&v, bs.data() + at, 8); return v; }
bytes    with(bytes bs, size_t at, uint64_t v) { std::memcpy(bs.data() + at, &v, 8); return bs; }

bool     has(const std::string& s, const std::string& p) { return s.find(p) != std::string::npos; }
uint64_t numAfter(const std::string& m, const std::string& key) {
  const size_t i = m.find(key);
  return i == std::string::npos ? 0 : std::strtoull(m.c_str() + i + key.size(), nullptr, 10);
}

// a refusal, with the numbers in its message
std::string refusal(const std::string& m) {
  std::ostringstream o;
  if      (has(m, "runs past the end of a"))        { o << "refused data " << numAfter(m, " at offset ") << " " << numAfter(m, " byte file ("); }
  else if (has(m, "past the end of a"))             { o << "refused count " << numAfter(m, " at offset ") << " " << numAfter(m, " elements of ") << " " << numAfter(m, " claims "); }
  else if (has(m, "too small to hold its length"))  { o << "refused capacity " << numAfter(m, " has a capacity of "); }
  else if (has(m, "past its capacity"))             { o << "refused length " << numAfter(m, " claims "); }
  else if (has(m, "series batch claims "))          { o << "refused batchcount " << numAfter(m, "series batch claims "); }
  else if (has(m, "links form a cycle"))            { o << "refused cycle"; }
  else if (has(m, ") overflows with values of "))   { o << "refused batchsize"; }
  else                                              { o << "other " << m; }
  return o.str();
}

// where in its file something mapped is, by the file's record of its mappings
bool placeOf(fregion::imagefile* f, const char* p, uint64_t* off, uint64_t* len) {
  auto a = f->allocs.find(const_cast<char*>(p));
  if (a == f->allocs.end()) { return false; }
  auto m = f->mappings.find(a->second.page);
  if (m == f->mappings.end()) { return false; }
  *off = m->second.base_page * f->page_size + static_cast<uint64_t>(p - m->second.base);
  *len = a->second.size;
  return true;
}

// what a reader that maps one range made of a file: the range, which is
// then given back, or the refusal
template <typename F>
  std::string says(fregion::imagefile* f, F read) {
    try {
      const char* p = reinterpret_cast<const char*>(read());
      uint64_t off = 0, len = 0;
      if (!placeOf(f, p, &off, &len)) { return "other unmapped"; }
      fregion::unmapFileData(f, p, top);
      return "ok " + std::to_string(off) + " " + std::to_string(len);
    } catch (std::exception& ex) {
      return refusal(ex.what());
    }
  }


// the values of a series whose first node the word at 'pos' names
template <typename T>
  std::string readSeries(const std::string& path, const std::string& name, uint64_t pos, size_t bsize) {
    fregion::imagefile* f = fregion::openFile(path, true);
    std::string r   = "vals";
    uint64_t    cur = 0, run = 0;
    auto flush = [&]() { if (run > 0) { r += " " + std::to_string(cur) + "*" + std::to_string(run); } run = 0; };
    try {
      fregion::binding b = f->bindings[name];
      b.offset = pos;
      std::set<char*> before;
      for (const auto& a : f->allocs) { before.insert(a.first); }

      fregion::rseries<T> s(f, name, fregion::store<T>::storeType(), b);
      const char* ending = "more";
      // (more values than a reader can come to: it goes on to a node for
      // each that the file has room for and one, and a node has a batch)
      const size_t most = (static_cast<size_t>(f->file_size) / 24 + 2) * (bsize + 1);
      for (size_t i = 0; i < most; ++i) {
        T x;
        if (!s.next(&x)) { ending = "end"; break; }
        // the batch is the one range the reader keeps mapped (a first batch
        // at the word that named the first node shares that word's record,
        // which went when the word was given back)
        uint64_t at = pos, len = 0;
        for (const auto& a : f->allocs) {
          if (before.count(a.first) == 0) { placeOf(f, a.first, &at, &len); }
        }
        if (at != cur) { flush(); }
        cur = at;
        ++run;
      }
      flush();
      r += std::string(" ") + ending;
    } catch (std::exception& ex) {
      flush();
      r += " " + refusal(ex.what());
    }
    fregion::closeFile(f);
    return r;
  }

struct Out {
  std::ofstream out;
  std::string   scratch;
  size_t        cases = 0;
  unsigned int  id    = 0;

  const bytes* base = nullptr;
  size_t       at   = 0;
  uint64_t     v    = 0;

  void image(const bytes& bs) {
    ++this->id;
    this->base = &bs;
    static const char* ds = "0123456789abcdef";
    this->out << "image " << this->id << " ";
    for (unsigned char c : bs) { this->out << ds[c >> 4] << ds[c & 0x0f]; }
    this->out << "\n";
  }
  // the file with one word changed
  void change(size_t cat, uint64_t cv) {
    this->at = cat;
    this->v  = cv;
    writeBytes(this->scratch, with(*this->base, cat, cv));
  }
  void unchanged() { change(0, word(*this->base, 0)); }

  std::ostream& line(const char* kind, uint64_t pos, uint64_t e) {
    ++this->cases;
    return this->out << "case " << this->id << " " << this->at << " " << this->v << " " << kind << " " << pos << " " << e;
  }

  // the readers of one value and of arrays, at some places and for some sizes
  void values(const nums& poss, const nums& eszs, bool plain, bool arrays, bool darrays) {
    hobbes::reader r(fregion::openFile(this->scratch, true));
    fregion::imagefile* f = r.fileData();
    for (uint64_t pos : poss) {
      for (uint64_t e : eszs) {
        if (plain) {
          line("value", pos, e) << " = " << says(f, [&]() { return r.unsafeLoad(pos, e); }) << "\n";
        }
        if (arrays) {
          line("array", pos, e)  << " = " << says(f, [&]() { return r.unsafeLoadArray(pos, e); }) << "\n";
          line("sarray", pos, e) << " = " << says(f, [&]() { return fregion::mapStoredArray(f, pos, e, "stored array"); }) << "\n";
          line("seq", pos, e)    << " = " << says(f, [&]() { size_t n = 0; return fregion::mapStoredSeq(f, pos, e, &n, "stored sequence"); }) << "\n";
        }
        if (darrays) {
          line("darray", pos, e) << " = " << says(f, [&]() { return r.unsafeLoadDArray(pos, e); }) << "\n";
        }
      }
    }
  }

  template <typename T>
    void series(const std::string& name, uint64_t pos, size_t bsize) {
      line("series", pos, fregion::store<T>::size()) << " " << bsize << " = " << readSeries<T>(this->scratch, name, pos, bsize) << "\n";
    }

  // a series read from where it is, with each word it follows changed in
  // turn, and from other places
  template <typename T>
    // (a node's link is set to that node and to the nodes before it too:
    // the reader goes round them for as many nodes as the file has room
    // for, and is then refused)
    void seriesChanges(const std::string& name, size_t bsize) {
      const bytes&   bs  = *this->base;
      const uint64_t F   = bs.size();
      const uint64_t bsz = fregion::batchByteCount<T>(bsize);

      fregion::imagefile* f = fregion::openFile(this->scratch, true);
      const uint64_t root = f->bindings[name].offset;
      fregion::closeFile(f);

      std::vector<uint64_t> nodes, batches;
      uint64_t n = word(bs, root);
      for (; word(bs, n) != 0; n = word(bs, n + 16)) {
        nodes.push_back(n);
        batches.push_back(word(bs, n + 8));
      }
      nums links = { 0, 1, 8, root, n, F - 24, F - 23, F - 8, F, F + 1, F - bsz, F - bsz + 1, b32, b63, top, top - 23, top - 7 };
      links.insert(nodes.begin(), nodes.end());
      links.insert(batches.begin(), batches.end());

      unchanged();
      for (uint64_t pos : nums{ root, 0, 8, nodes[0], batches[0], F - 8, F - 7, F, b63, top, top - 7 }) {
        series<T>(name, pos, bsize);
      }
      for (uint64_t v : links) { change(root, v); series<T>(name, root, bsize); }
      for (uint64_t v : nums{ 1, 2, top }) { change(n, v); series<T>(name, root, bsize); }
      for (size_t i = 0; i < nodes.size(); ++i) {
        for (uint64_t v : nums{ 0, 1, 2, top }) { change(nodes[i], v); series<T>(name, root, bsize); }
        for (uint64_t v : links) {
          change(nodes[i] + 8, v);  series<T>(name, root, bsize);
          change(nodes[i] + 16, v); series<T>(name, root, bsize);
        }
        for (uint64_t v : nums{ 0, 1, bsize - 1, bsize, bsize + 1, b32, b63, top }) { change(batches[i], v); series<T>(name, root, bsize); }
      }
    }
};

template <typename T>
  void batchSizes(Out* w, unsigned int* rnd) {
    auto next = [rnd]() { *rnd = *rnd * 1103515245u + 12345u; return static_cast<uint64_t>((*rnd >> 16) & 0x7fff); };
    const uint64_t e = fregion::store<T>::size();
    for (int i = 0; i < 150; ++i) {
      const uint64_t around = i % 3 == 0 ? 0 : (i % 3 == 1 ? (top - 16) / e : top / e);
      const uint64_t bs     = around + next() % 6 - std::min<uint64_t>(around, 3);
      w->out << "batch " << e << " " << bs << " = ";
      try { w->out << fregion::batchByteCount<T>(bs) << "\n"; } catch (std::exception& ex) { w->out << refusal(ex.what()) << "\n"; }
      ++w->cases;
    }
  }

DEFINE_STRUCT(Wide, (long, a), (long, b));

} // namespace

TEST(LeanFRegionValues, Written) {
  const char* path = std::getenv("HOBBES_LEAN_FREGIONVALUES");
  if (path == nullptr || *path == '\0') {
    return;
  }
  Out w;
  w.out.open(path);
  EXPECT_TRUE(static_cast<bool>(w.out));
  w.scratch = std::string(path) + ".scratch";
  const std::string real = std::string(path) + ".real";

  // a file with arrays, arrays with a capacity, and a value
  struct Stored { uint64_t at; uint64_t esz; uint64_t len; };
  std::vector<Stored> arrays, darrays;
  unlink(real.c_str());
  {
    hobbes::writer f(real);
    for (const auto& a : std::vector<std::pair<uint64_t, uint64_t>>{ { 4, 10 }, { 1, 37 }, { 16, 3 }, { 8, 0 } }) {
      arrays.push_back({ f.unsafeStoreArrayToOffset(a.first, a.second), a.first, a.second });
    }
    for (const auto& a : std::vector<std::pair<uint64_t, uint64_t>>{ { 8, 5 }, { 3, 20 } }) {
      darrays.push_back({ f.unsafeStoreDArrayToOffset(a.first, a.second), a.first, a.second });
    }
    f.unsafeStoreToOffset(24, 8);
  }
  bytes fa = readBytes(real);
  for (const auto& d : darrays) { fa = with(fa, d.at + 8, d.len); }
  const uint64_t F = fa.size();
  w.image(fa);

  const nums eszs = { 0, 1, 3, 4, 8, 16, 4096, b32, b61, b63, top };
  // what a word that counts something at 'at' is set to
  auto counts = [&](uint64_t at, uint64_t was) {
    nums vs = { 0, 1, was - 1, was + 1, 15, 16, 17, F - at, F - at - 1, F - at + 1, F - at - 8, F - at - 7,
                b32, b61, b61 + 1, b63, top, top - 7, top / 3 + 1 };
    for (uint64_t e : { 3, 4, 8, 16 }) { vs.insert((F - at - 8) / e); vs.insert((F - at - 8) / e + 1); }
    return vs;
  };
  w.unchanged();
  nums places = { 0, 1, 8, F - 25, F - 24, F - 16, F - 9, F - 8, F - 7, F - 1, F, F + 1, b32, b63, top - 16, top - 8, top - 7, top };
  for (const auto& a : arrays)  { places.insert(a.at); places.insert(a.at + 1); }
  for (const auto& d : darrays) { places.insert(d.at); places.insert(d.at + 8); }
  w.values(places, { 0, 1, 8, 16, 24, F, b61, top }, true, true, true);
  for (const auto& a : arrays) {
    for (uint64_t v : counts(a.at, a.len)) { w.change(a.at, v); w.values({ a.at }, eszs, false, true, false); }
  }
  for (const auto& d : darrays) {
    for (uint64_t v : counts(d.at, word(fa, d.at))) { w.change(d.at, v);     w.values({ d.at }, eszs, false, false, true); }
    for (uint64_t v : counts(d.at, d.len))          { w.change(d.at + 8, v); w.values({ d.at }, eszs, false, false, true); }
  }

  // a file with series, in small batches: of several batches, of values of
  // one byte and of sixteen, and one with no values
  unlink(real.c_str());
  {
    fregion::writer f(real);
    auto& ls = f.series<long>("longs", 4);
    for (long i = 0; i < 10; ++i) { ls(i * i); }
    auto& cs = f.series<char>("chars", 5);
    for (int i = 0; i < 12; ++i) { cs(static_cast<char>('a' + i)); }
    Wide x; x.a = 1; x.b = 2;
    f.series<Wide>("wide", 3)(x);
    f.series<long>("none", 4);
  }
  const bytes fs = readBytes(real);
  // (and again with every batch's count set to nothing, where the reader
  // walks from node to node looking for a value)
  bytes fz = fs;
  {
    fregion::imagefile* f = fregion::openFile(real, true);
    for (const char* name : { "longs", "chars", "wide" }) {
      for (uint64_t n = word(fs, f->bindings[name].offset); word(fs, n) != 0; n = word(fs, n + 16)) { fz = with(fz, word(fs, n + 8), 0); }
    }
    fregion::closeFile(f);
  }
  for (const bytes* img : std::vector<const bytes*>{ &fs, &fz }) {
    w.image(*img);
    w.unchanged();
    w.seriesChanges<long>("longs", 4);
    w.seriesChanges<char>("chars", 5);
    w.seriesChanges<Wide>("wide", 3);
    w.seriesChanges<long>("none", 4);
  }

  unsigned int rnd = 24680;
  batchSizes<char>(&w, &rnd);
  batchSizes<int>(&w, &rnd);
  batchSizes<long>(&w, &rnd);
  batchSizes<Wide>(&w, &rnd);

  unlink(real.c_str());
  unlink(w.scratch.c_str());
  w.out.flush();
  EXPECT_TRUE(static_cast<bool>(w.out));
  EXPECT_TRUE(w.cases > 5000);
}
