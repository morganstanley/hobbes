/*
 * The group LeanFRegion: has the model's reader of a storage file's page
 * table and bindings (lean/HobbesCore/FRegion.lean) checked against readFile
 * (include/hobbes/fregion.H).
 *
 * With HOBBES_LEAN_FREGION naming a file, it writes there the bytes of some
 * storage files,
 *
 *   image ID HEX
 *
 * some written by fregion::writer and some put together here with a small
 * page size, so that the page table runs on from one page into another. For
 * each, and for copies cut short and with one byte changed, it opens the
 * file to be read and writes what readFile made of it:
 *
 *   case ID whole 0 0 OUTCOME
 *   case ID cut LENGTH 0 OUTCOME
 *   case ID set OFFSET BYTE OUTCOME
 *   case ID put2 OFFSET NUMBER OUTCOME
 *   case ID put8 OFFSET NUMBER OUTCOME
 *
 * ('put2' and 'put8': a number of two or of eight bytes written at an
 * offset. For a file that reads, these are aimed at what the reader follows:
 * each link from one page of the page table to the next is set to page 0, to
 * the page it is in, to each page the table was in before, to the pages
 * either side of the one it named, to the last page of the file and past it,
 * and to the largest numbers; each length in a binding is set to 0, to 1, to
 * one less and one more than it was, to what is left of its page and of the
 * file and one either side of that, and to the largest numbers; and the entry
 * of each page that holds bindings is given other counts of bytes used and
 * other kinds of page.)
 *
 * where OUTCOME is
 *
 *   ok PAGESIZE VERSION PAGE,... TOCPAGE,... NAME/OFFSET/BOFFSET/TYPE;...
 *
 * (names and types in hex), or 'error' and which: eof, magic, version,
 * pagesize, link, pageindex, or other.
 *
 * It also writes what the checks on an offset or a count read from a file
 * say for some numbers (ensureDataInFile, ensureCountInFile and
 * ensureLinksEndInFile), each 'ok' or 'refused':
 *
 *   check data FILESIZE OFFSET SIZE SAYS
 *   check count READONLY FILESIZE OFFSET ELEMENTSIZE COUNT SAYS
 *   check links FILESIZE STEPS NODESIZE SAYS
 *
 * 'difftest --fregion' has the model read each file and make each check,
 * and compares.
 */
#include <hobbes/fregion.H>
#include "test.H"

#include <algorithm>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <functional>
#include <set>
#include <string>
#include <vector>

#include <unistd.h>

using namespace hobbes;

namespace {

using bytes = std::vector<unsigned char>;

std::string hex(const unsigned char* b, size_t n) {
  static const char* ds = "0123456789abcdef";
  std::string r;
  r.reserve(n * 2);
  for (size_t i = 0; i < n; ++i) {
    r.push_back(ds[b[i] >> 4]);
    r.push_back(ds[b[i] & 0x0f]);
  }
  return r;
}
std::string hex(const bytes& bs)       { return hex(bs.data(), bs.size()); }
std::string hex(const std::string& s)  { return hex(reinterpret_cast<const unsigned char*>(s.data()), s.size()); }

bool has(const std::string& s, const std::string& p) { return s.find(p) != std::string::npos; }

void writeBytes(const std::string& path, const bytes& bs) {
  std::ofstream f(path, std::ios::binary | std::ios::trunc);
  f.write(reinterpret_cast<const char*>(bs.data()), static_cast<std::streamsize>(bs.size()));
}

bytes readBytes(const std::string& path) {
  std::ifstream f(path, std::ios::binary);
  return bytes(std::istreambuf_iterator<char>(f), std::istreambuf_iterator<char>());
}

// what readFile makes of a file with these bytes
std::string outcome(const std::string& path, const bytes& bs) {
  if (bs.empty()) {
    // (openFile takes a file of no bytes to be a new one, and does not read it)
    return "skip";
  }
  writeBytes(path, bs);
  try {
    fregion::imagefile* f = fregion::openFile(path, true);
    std::string r = "ok " + std::to_string(f->page_size) + " " + std::to_string(f->version) + " ";
    for (size_t i = 0; i < f->pages.size(); ++i) {
      r += (i == 0 ? "" : ",") + std::to_string(f->pages[i].ptfd);
    }
    r += " ";
    for (size_t i = 0; i < f->tocpages.size(); ++i) {
      r += (i == 0 ? "" : ",") + std::to_string(f->tocpages[i]);
    }
    r += " ";
    for (const auto& b : f->bindings) {
      r += hex(b.first) + "/" + std::to_string(b.second.offset) + "/" + std::to_string(b.second.boffset) + "/" + hex(b.second.type) + ";";
    }
    fregion::closeFile(f);
    return r;
  } catch (std::exception& ex) {
    const std::string m = ex.what();
    if (has(m, "page table continues on page") || has(m, "page table returns to page")) { return "error link"; }
    if (has(m, "is outside the page table"))                                          { return "error pageindex"; }
    if (has(m, "Empty read error") || has(m, "bytes remaining") || has(m, ") overflows")) { return "error eof"; }
    if (has(m, "Cannot read file format version"))                                    { return "error version"; }
    if (has(m, "System page size"))                                                   { return "error pagesize"; }
    if (has(m, "Not a valid structured data file: " + path))                          { return "error magic"; }
    return "error other";
  }
}

void put(bytes* bs, size_t at, uint64_t x, size_t n) {
  if (bs->size() < at + n) {
    bs->resize(at + n, 0);
  }
  std::memcpy(bs->data() + at, &x, n);
}

size_t putBinding(bytes* bs, size_t at, const std::string& name, const bytes& type, uint64_t offset) {
  put(bs, at, offset, 8);              at += 8;
  put(bs, at, name.size(), 8);         at += 8;
  for (char c : name)           { put(bs, at, static_cast<unsigned char>(c), 1); ++at; }
  put(bs, at, type.size(), 8);         at += 8;
  for (unsigned char c : type)  { put(bs, at, c, 1); ++at; }
  return at;
}

// a file of 'pages' pages of 'ps' bytes: page 1 holds three bindings, pages 2
// and 3 hold bindings that run on from one into the other, the page table
// goes on in the pages 'tocs', in that order, as far as it does not fit the
// first page, and the rest hold data
bytes madeImage(size_t ps, size_t pages, const std::vector<size_t>& tocs = { 5 }) {
  bytes bs(ps * pages, 0);
  put(&bs, 0, HFREGION_FILE_PREFIX_BYTES, 4);
  put(&bs, 4, ps, 2);
  put(&bs, 6, HFREGION_CURRENT_FILE_FORMAT_VERSION, 2);

  bytes ty0 = { 0, 0, 0, 0, 3, 0, 0, 0, 0, 0, 0, 0, 'i', 'n', 't', 0 };
  bytes ty1(40, 7);

  size_t at = ps;
  at = putBinding(&bs, at, "x", ty0, 4 * ps);
  at = putBinding(&bs, at, "a longer name", ty1, 4 * ps + 8);
  at = putBinding(&bs, at, "", bytes(), 4 * ps + 16);
  const size_t used1 = at - ps;

  at = 2 * ps;
  at = putBinding(&bs, at, "y", ty1, 4 * ps + 24);
  at = putBinding(&bs, at, std::string(ps - 60, 'n'), ty0, 4 * ps + 32);
  at = putBinding(&bs, at, "x", ty1, 4 * ps + 40); // (a second binding of a name: the later one is kept)
  const size_t used3 = at - 3 * ps;

  std::vector<uint16_t> table;
  for (size_t p = 0; p < pages; ++p) {
    if (p == 0 || std::find(tocs.begin(), tocs.end(), p) != tocs.end()) { table.push_back(fregion::pagedata::encode(fregion::pagetype::toc, 0)); }
    else if (p == 1)        { table.push_back(fregion::pagedata::encode(fregion::pagetype::environment, static_cast<uint16_t>(ps - used1))); }
    else if (p == 2)        { table.push_back(fregion::pagedata::encode(fregion::pagetype::environment, 0)); }
    else if (p == 3)        { table.push_back(fregion::pagedata::encode(fregion::pagetype::environment, static_cast<uint16_t>(ps - used3))); }
    else                    { table.push_back(fregion::pagedata::encode(fregion::pagetype::data, static_cast<uint16_t>(p % 200))); }
  }

  size_t pos = 8;
  size_t toc = 0;
  for (uint16_t e : table) {
    put(&bs, pos, e, 2);
    pos += 2;
    if (ps - pos % ps == 8) {
      const size_t next = tocs.at(toc++);
      put(&bs, pos, next, 8);
      pos = ps * next;
    }
  }
  put(&bs, pos, 0, 2);
  return bs;
}

// Where a file that reads keeps what the reader follows: the links of its
// page table, the lengths in its bindings, and the entries of the pages that
// hold bindings.
struct Layout {
  size_t              ps = 0;
  std::vector<size_t> tocpages;
  std::vector<size_t> lengths;
  std::vector<size_t> envEntries;
  size_t              tableEnd = 0;
};

bool layoutOf(const std::string& path, const bytes& bs, Layout* l) {
  if (bs.empty()) {
    return false;
  }
  writeBytes(path, bs);
  try {
    fregion::imagefile* f = fregion::openFile(path, true);
    l->ps = f->page_size;
    l->tocpages.assign(f->tocpages.begin(), f->tocpages.end());
    for (const auto& b : f->bindings) {
      l->lengths.push_back(b.second.boffset + 8);
      l->lengths.push_back(b.second.boffset + 16 + b.first.size());
    }
    size_t pos = 8;
    size_t toc = 0;
    for (size_t p = 0; p < f->pages.size(); ++p) {
      if (f->pages[p].type() == fregion::pagetype::environment) {
        l->envEntries.push_back(pos);
      }
      pos += 2;
      if (l->ps - pos % l->ps == 8 && toc + 1 < l->tocpages.size()) {
        pos = l->ps * l->tocpages[++toc];
      }
    }
    l->tableEnd = pos;
    fregion::closeFile(f);
    return true;
  } catch (std::exception&) {
    return false;
  }
}

struct Writer {
  size_t        aimedChanges = 0;
  std::ofstream out;
  std::string   scratch;
  unsigned int  rnd = 54321;
  unsigned int  id  = 0;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }

  void line(const char* kind, size_t a, size_t b, const bytes& bs) {
    const std::string o = outcome(this->scratch, bs);
    if (o != "skip") {
      this->out << "case " << this->id << " " << kind << " " << a << " " << b << " " << o << "\n";
    }
  }

  // 'interesting': where the header, the page table and the bindings are
  void image(const bytes& bs, const std::vector<size_t>& interesting, size_t changes) {
    ++this->id;
    this->out << "image " << this->id << " " << hex(bs) << "\n";
    line("whole", 0, 0, bs);

    for (size_t n = 1; n < 20 && n < bs.size(); ++n) {
      line("cut", n, 0, bytes(bs.begin(), bs.begin() + static_cast<std::ptrdiff_t>(n)));
    }
    for (size_t at : interesting) {
      for (size_t d = 0; d < 48; d += 7) {
        const size_t n = at + d;
        if (n < bs.size()) {
          line("cut", n, 0, bytes(bs.begin(), bs.begin() + static_cast<std::ptrdiff_t>(n)));
        }
      }
    }

    // each byte of the header, to a few values
    for (size_t at = 0; at < 12 && at < bs.size(); ++at) {
      for (unsigned int v : { 0u, 1u, 2u, 0xffu }) {
        set(bs, at, static_cast<unsigned char>(v));
      }
    }
    // bytes near where something is, to small numbers (a page of the file, a
    // short length) as often as to anything
    for (size_t k = 0; k < changes; ++k) {
      const size_t at = interesting[next() % interesting.size()] + next() % 64;
      const unsigned char v = (k % 3 == 0) ? static_cast<unsigned char>(next()) : static_cast<unsigned char>(next() % 8);
      if (at < bs.size()) {
        set(bs, at, v);
      }
    }
    // (the model reads a file as a list of bytes, so not in the largest file)
    if (bs.size() <= 131072) {
      aimed(bs);
    }
  }

  // a number of 'n' bytes written at an offset
  void putAt(const bytes& bs, size_t at, uint64_t v, size_t n) {
    if (at + n > bs.size()) {
      return;
    }
    bytes m = bs;
    std::memcpy(m.data() + at, &v, n);
    if (m != bs) {
      line(n == 2 ? "put2" : "put8", at, v, m);
      ++this->aimedChanges;
    }
  }

  // the changes aimed at the links and lengths of the image last written
  void aimed(const bytes& bs) {
    Layout l;
    if (!layoutOf(this->scratch, bs, &l)) {
      return;
    }
    const uint64_t top   = ~uint64_t(0);
    const uint64_t pages = bs.size() / l.ps;

    for (size_t i = 0; i + 1 < l.tocpages.size(); ++i) {
      const size_t   at   = l.tocpages[i] * l.ps + l.ps - 8;
      const uint64_t next = l.tocpages[i + 1];
      std::set<uint64_t> vs = { 0, 1, next - 1, next + 1, pages - 1, pages, pages + 1, top, top - 1,
                                uint64_t(1) << 63, uint64_t(1) << 32, (uint64_t(1) << 32) + next };
      for (size_t j = 0; j <= i; ++j) {
        vs.insert(l.tocpages[j]);
      }
      for (size_t j = i + 2; j < l.tocpages.size(); ++j) {
        vs.insert(l.tocpages[j]);
      }
      for (uint64_t v : vs) {
        putAt(bs, at, v, 8);
      }
    }

    for (size_t at : l.lengths) {
      if (at + 8 > bs.size()) {
        continue;
      }
      uint64_t v = 0;
      std::memcpy(&v, bs.data() + at, 8);
      const uint64_t inPage = l.ps - (at + 8) % l.ps;
      const uint64_t inFile = bs.size() - (at + 8);
      for (uint64_t nv : std::set<uint64_t>{ 0, 1, v - 1, v + 1, inPage - 1, inPage, inPage + 1,
                                             inFile - 1, inFile, inFile + 1, top, uint64_t(1) << 63 }) {
        putAt(bs, at, nv, 8);
      }
    }

    for (size_t at : l.envEntries) {
      if (at + 2 > bs.size()) {
        continue;
      }
      uint16_t e = 0;
      std::memcpy(&e, bs.data() + at, 2);
      const uint16_t avail = e & 0x3FFF;
      for (uint16_t a : std::set<uint16_t>{ 0, 1, static_cast<uint16_t>(avail - 1), static_cast<uint16_t>(avail + 1),
                                            static_cast<uint16_t>(l.ps - 1), static_cast<uint16_t>(l.ps), 16383 }) {
        putAt(bs, at, fregion::pagedata::encode(fregion::pagetype::environment, a & 16383), 2);
      }
      putAt(bs, at, fregion::pagedata::encode(fregion::pagetype::data, avail), 2);
      putAt(bs, at, fregion::pagedata::encode(fregion::pagetype::toc, 0), 2);
      putAt(bs, at, 0, 2);
    }

    // the entry that ends the table
    for (uint16_t e : { fregion::pagedata::encode(fregion::pagetype::data, 0),
                        fregion::pagedata::encode(fregion::pagetype::toc, 0),
                        fregion::pagedata::encode(fregion::pagetype::environment, 0),
                        static_cast<uint16_t>(0xffff) }) {
      putAt(bs, l.tableEnd, e, 2);
    }
  }

  void set(const bytes& bs, size_t at, unsigned char v) {
    if (bs[at] != v) {
      bytes m = bs;
      m[at] = v;
      line("set", at, v, m);
    }
  }
};

DEFINE_STRUCT(Point, (int, x), (double, y));

} // namespace

TEST(LeanFRegion, Written) {
  const char* path = std::getenv("HOBBES_LEAN_FREGION");
  if (path == nullptr || *path == '\0') {
    return;
  }
  Writer w;
  w.out.open(path);
  EXPECT_TRUE(static_cast<bool>(w.out));
  w.scratch = std::string(path) + ".scratch";

  // files put together here, with the smallest page size there is
  // (the model reads a file as a list of bytes, so the larger files get fewer changes)
  w.image(madeImage(256, 8),   { 0, 256, 512, 700, 768 }, 2000);
  w.image(madeImage(512, 8),   { 0, 512, 1024, 1500, 1536 }, 1000);
  w.image(madeImage(256, 124), { 0, 200, 256, 512, 700, 768, 1280 }, 400);
  // (with a page table that runs through three and through four pages, not in
  // the order of the pages)
  w.image(madeImage(256, 250, { 9, 6 }),        { 0, 200, 256, 768, 1536, 2304 }, 40);
  w.image(madeImage(256, 372, { 300, 4, 371 }), { 0, 200, 256, 768, 1024, 76800, 94976 }, 40);

  // files fregion::writer wrote
  const std::string real = std::string(path) + ".real";
  {
    unlink(real.c_str());
    fregion::writer f(real);
    auto& ints = f.series<int>("ints");
    for (int i = 0; i < 10; ++i) { ints(i); }
    auto& ps = f.series<Point>("points");
    Point p; p.x = 1; p.y = 2.5;
    ps(p);
    f.series<std::string>("names")("one");
  }
  bytes rb = readBytes(real);
  const size_t sysps = static_cast<size_t>(sysconf(_SC_PAGESIZE));
  std::vector<size_t> where = { 0 };
  for (size_t p = 1; p * sysps < rb.size() && p < 6; ++p) {
    where.push_back(p * sysps);
  }
  w.image(rb, where, 100);

  // more of them: with no series, with many series of different types and a
  // few values each, and with series of many values, all in small batches (the
  // model reads a file as a list of bytes, so the files are kept small)
  for (int kind = 0; kind < 3; ++kind) {
    unlink(real.c_str());
    {
      fregion::writer f(real);
      if (kind == 1) {
        for (int i = 0; i < 4; ++i) {
          const std::string n = std::to_string(i);
          f.series<int>("an int series " + n, 8)(i);
          f.series<double>("d" + n, 8)(i * 0.5);
          f.series<std::string>(std::string(40 + 30 * static_cast<size_t>(i), 's') + n, 8)("a value");
          Point p; p.x = i; p.y = -1.0;
          f.series<Point>("points/" + n, 8)(p);
        }
        f.series<short>("s", 8)(static_cast<short>(7));
      } else if (kind == 2) {
        auto& ps = f.series<Point>("pts", 64);
        for (int i = 0; i < 1500; ++i) { Point p; p.x = i; p.y = i * 0.25; ps(p); }
        auto& ls = f.series<long>("longs", 16);
        for (long i = 0; i < 400; ++i) { ls(i * i); }
        auto& ss = f.series<std::string>("strings", 8);
        for (int i = 0; i < 60; ++i) { ss(std::string(static_cast<size_t>(i), 'x')); }
      }
    }
    rb = readBytes(real);
    where = { 0 };
    for (size_t p = 1; p * sysps < rb.size() && p < 6; ++p) {
      where.push_back(p * sysps);
    }
    w.image(rb, where, 40);
  }

  // the checks an offset or a count read from a file goes through before it
  // is used, on a file of some size (with no descriptor to ask for another)
  {
    unsigned int rnd = 13579;
    auto next = [&rnd]() { rnd = rnd * 1103515245u + 12345u; return static_cast<size_t>((rnd >> 16) & 0x7fff); };
    // a number near nothing, near 'around', or near as large as there is
    auto pick = [&next](size_t around) {
      switch (next() % 6) {
      case 0:  return next() % 4;
      case 1:  return around - std::min(around, next() % 4);
      case 2:  return around + next() % 4;
      case 3:  return next() % (around + 1);
      case 4:  return static_cast<size_t>(-1) - next() % 4;
      default: return (static_cast<size_t>(1) << (next() % 64)) + next() % 3;
      }
    };
    auto says = [](const std::function<void()>& check) {
      try { check(); return "ok"; } catch (std::exception&) { return "refused"; }
    };
    for (unsigned int i = 0; i < 6000; ++i) {
      fregion::imagefile f;
      f.readonly  = next() % 2 == 0;
      f.file_size = next() % 5 == 0 ? next() % 3 : next() * (1 + next() % 7);

      const size_t fpos = pick(f.file_size);
      const size_t sz   = pick(f.file_size - std::min(f.file_size, fpos));
      w.out << "check data " << f.file_size << " " << fpos << " " << sz << " "
            << says([&]() { fregion::ensureDataInFile(&f, fpos, sz, "data"); }) << "\n";

      const size_t esz = next() % 4 == 0 ? 0 : (next() % 3 == 0 ? 1 + next() % 4096 : 1 + next() % 16);
      const size_t n   = pick((f.file_size - std::min(f.file_size, fpos)) / (esz == 0 ? 1 : esz));
      w.out << "check count " << (f.readonly ? 1 : 0) << " " << f.file_size << " " << fpos << " " << esz << " " << n << " "
            << says([&]() { fregion::ensureCountInFile(&f, fpos, esz, n, "count"); }) << "\n";

      const size_t node  = 1 + next() % 64;
      const size_t steps = pick(1 + f.file_size / node);
      w.out << "check links " << f.file_size << " " << steps << " " << node << " "
            << says([&]() { fregion::ensureLinksEndInFile(&f, steps, node, "links"); }) << "\n";
    }
  }

  unlink(real.c_str());
  unlink(w.scratch.c_str());
  w.out.flush();
  EXPECT_TRUE(static_cast<bool>(w.out));
  // (the links and lengths were found)
  EXPECT_TRUE(w.aimedChanges > 500);
}
