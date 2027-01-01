/*
 * The group LeanTypeCodec: has the model's reader of a type's description
 * (lean/HobbesCore/TypeCodec.lean) checked against decode (lang/type.C).
 *
 * With HOBBES_LEAN_TYPECODEC naming a file, it writes there
 *
 *   (enc HEX same|other|refused)
 *
 * for the bytes encode gives each of a set of types: types made here to have
 * every kind of type among them, types made at random of the kinds a storage
 * file holds, and the type of everything the prelude binds. After each come the same bytes cut short and with one byte changed,
 * and with one of the lengths and counts in them changed (to 0, to 1, to one
 * less and a little more than it was, to the largest number, and to what
 * would take the read just to the end of the buffer and one past it),
 * with what decode made of them:
 *
 *   (dec HEX ok|truncated|malformed|deep|refused ok|truncated|count|malformed|deep|refused)
 *
 * 'refused' is any error but the three the reading of bytes itself gives:
 * a description that was read, and then turned down for what it says.
 *
 * The second outcome of a (dec ...) is what ty::decode (reflect.H), the reader
 * a program has that reads storage files without the compiler, made of the
 * same bytes ('count': a count the buffer has no room for). The word after
 * the bytes of an (enc ...) says whether ty::decode read them and ty::encoding
 * wrote the same bytes for what it read.
 *
 * 'difftest --typecodec' has the model read each. It has to read an (enc ...)
 * and write the same bytes for what it read, and it has to make of a
 * (dec ...) what decode did, unless that was 'refused'; and the same for its
 * model of ty::decode.
 */
#include <hobbes/hobbes.H>
#include <hobbes/lang/type.H>
#include <hobbes/reflect.H>
#include "test.H"

#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <set>
#include <string>
#include <vector>

using namespace hobbes;

namespace {

using bytes = std::vector<unsigned char>;

std::string hex(const bytes& bs) {
  static const char* ds = "0123456789abcdef";
  std::string r;
  r.reserve(bs.size() * 2);
  for (unsigned char b : bs) {
    r.push_back(ds[b >> 4]);
    r.push_back(ds[b & 0x0f]);
  }
  return r;
}

bool startsWith(const std::string& s, const char* p) {
  return s.compare(0, std::char_traits<char>::length(p), p) == 0;
}

std::string outcome(const bytes& bs) {
  try {
    decode(bs);
    return "ok";
  } catch (std::exception& ex) {
    const std::string m = ex.what();
    if (startsWith(m, "Encoded type information is truncated")) { return "truncated"; }
    if (startsWith(m, "Malformed monotype encoding"))           { return "malformed"; }
    if (startsWith(m, "Encoded data nests more than"))          { return "deep"; }
    return "refused";
  }
}

// what ty::decode makes of the same bytes
std::string reflectOutcome(const bytes& bs) {
  try {
    ty::decode(bs);
    return "ok";
  } catch (std::exception& ex) {
    const std::string m = ex.what();
    if (startsWith(m, "Invalid type encoding, expected data not available"))        { return "truncated"; }
    if (startsWith(m, "Invalid type encoding, expected string data not available")) { return "truncated"; }
    if (startsWith(m, "Invalid type encoding, element count exceeds"))              { return "count"; }
    if (startsWith(m, "Invalid type description"))                                  { return "malformed"; }
    if (startsWith(m, "Type description nesting exceeds"))                          { return "deep"; }
    return "refused";
  }
}

// whether ty::decode reads the bytes and ty::encoding writes them again
std::string reflectRewrites(const bytes& bs) {
  try {
    return ty::encoding(ty::decode(bs)) == bs ? "same" : "other";
  } catch (std::exception&) {
    return "refused";
  }
}

// types that have every kind of type among them
MonoTypes madeTypes() {
  MonoTypes ts;
  for (const char* p : { "unit", "bool", "char", "byte", "short", "int", "long", "int128", "float", "double" }) {
    ts.push_back(primty(p));
  }
  MonoTypePtr i = primty("int");
  MonoTypePtr d = primty("double");

  ts.push_back(arrayty(i));
  ts.push_back(arrayty(arrayty(primty("char"))));
  ts.push_back(FixedArray::make(d, TLong::make(3)));
  ts.push_back(FixedArray::make(i, TVar::make("n")));
  ts.push_back(functy(list(i, d), primty("bool")));
  ts.push_back(functy(list(primty("unit")), arrayty(i)));
  ts.push_back(tuplety(list(i, d, arrayty(primty("char")))));
  ts.push_back(sumtype(i, d));

  Record::Members rms;
  rms.push_back(Record::Member("x", i));
  rms.push_back(Record::Member("y", d));
  rms.push_back(Record::Member("name", arrayty(primty("char"))));
  ts.push_back(Record::make(rms));

  Variant::Members vms;
  vms.push_back(Variant::Member("none", primty("unit"), 0));
  vms.push_back(Variant::Member("some", i, 1));
  vms.push_back(Variant::Member("many", arrayty(i), 7));
  ts.push_back(Variant::make(vms));

  ts.push_back(TVar::make("a"));
  ts.push_back(TGen::make(0));
  ts.push_back(TGen::make(3));
  ts.push_back(TString::make("a string"));
  ts.push_back(TString::make(""));
  ts.push_back(TLong::make(0));
  ts.push_back(TLong::make(-1));
  ts.push_back(TLong::make(1L << 40));
  ts.push_back(OpaquePtr::make("std::thing", 24, true));
  ts.push_back(OpaquePtr::make("FILE", 0, false));
  ts.push_back(Exists::make("E", tuplety(list(TVar::make("E"), functy(list(TVar::make("E")), i)))));
  ts.push_back(Recursive::make("x", sumtype(primty("unit"), tuplety(list(i, TVar::make("x"))))));
  ts.push_back(TAbs::make(str::strings("a", "b"), tuplety(list(TVar::make("a"), TVar::make("b")))));
  ts.push_back(TApp::make(primty("list"), list(i)));
  ts.push_back(TApp::make(TAbs::make(str::strings("a"), arrayty(TVar::make("a"))), list(d)));
  ts.push_back(Prim::make("mine", tuplety(list(i, i))));
  ts.push_back(Prim::make("fileref", TAbs::make(str::strings("x"), primty("long"))));
  ts.push_back(TApp::make(Prim::make("fileref", TAbs::make(str::strings("x"), primty("long"))), list(arrayty(i))));
  return ts;
}

// Where the lengths and counts are in the bytes encode wrote for a type:
// the place of each, and the least bytes one of what it counts takes (1 for
// the length of a string).
struct Field {
  size_t at;
  size_t unit;
};

bool u32At(const bytes& bs, size_t* n, uint32_t* v) {
  if (*n > bs.size() || bs.size() - *n < 4) { return false; }
  std::memcpy(v, bs.data() + *n, 4);
  *n += 4;
  return true;
}

bool u64At(const bytes& bs, size_t* n, uint64_t* v, size_t unit, std::vector<Field>* fs) {
  if (*n > bs.size() || bs.size() - *n < 8) { return false; }
  std::memcpy(v, bs.data() + *n, 8);
  if (unit != 0) { fs->push_back(Field{*n, unit}); }
  *n += 8;
  return true;
}

bool strAt(const bytes& bs, size_t* n, std::vector<Field>* fs) {
  uint64_t sz = 0;
  if (!u64At(bs, n, &sz, 1, fs) || bs.size() - *n < sz) { return false; }
  *n += sz;
  return true;
}

bool typeAt(const bytes& bs, size_t* n, std::vector<Field>* fs) {
  uint32_t tag = 0, w = 0;
  uint64_t c = 0;
  if (!u32At(bs, n, &tag)) { return false; }
  switch (tag) {
  case 0:
    if (!strAt(bs, n, fs) || *n >= bs.size()) { return false; }
    return bs[(*n)++] == 0 || typeAt(bs, n, fs);
  case 1:
    if (!strAt(bs, n, fs) || !u32At(bs, n, &w) || *n >= bs.size()) { return false; }
    ++*n;
    return true;
  case 2: case 10: case 14:
    return strAt(bs, n, fs);
  case 3:
    return u32At(bs, n, &w);
  case 4: case 8:
    return typeAt(bs, n, fs) && typeAt(bs, n, fs);
  case 5:
    return typeAt(bs, n, fs);
  case 6: case 7:
    if (!u64At(bs, n, &c, 16, fs)) { return false; }
    for (uint64_t i = 0; i < c; ++i) {
      if (!strAt(bs, n, fs) || !u32At(bs, n, &w) || !typeAt(bs, n, fs)) { return false; }
    }
    return true;
  case 9: case 13:
    return strAt(bs, n, fs) && typeAt(bs, n, fs);
  case 11:
    return u64At(bs, n, &c, 0, fs);
  case 12:
    if (!typeAt(bs, n, fs) || !u64At(bs, n, &c, 4, fs)) { return false; }
    for (uint64_t i = 0; i < c; ++i) {
      if (!typeAt(bs, n, fs)) { return false; }
    }
    return true;
  case 15:
    if (!u64At(bs, n, &c, 8, fs)) { return false; }
    for (uint64_t i = 0; i < c; ++i) {
      if (!strAt(bs, n, fs)) { return false; }
    }
    return typeAt(bs, n, fs);
  default:
    return false;
  }
}

struct Writer {
  std::ofstream      out;
  size_t             fieldChanges = 0;
  std::set<std::string> seen;
  unsigned int       rnd = 12345;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }

  // a type of the kinds a storage file holds, which are the kinds reflect.H has
  MonoTypePtr stored(unsigned int depth) {
    static const char* prims[] = { "unit", "bool", "char", "byte", "short", "int", "long", "float", "double" };
    const unsigned int k = depth == 0 ? 0 : next() % 9;
    switch (k) {
    default:
      return primty(prims[next() % 9]);
    case 2:
      return arrayty(stored(depth - 1));
    case 3:
      return FixedArray::make(stored(depth - 1), TLong::make(static_cast<long>(next() % 17)));
    case 4: {
      Record::Members ms;
      const unsigned int n = 1 + next() % 4;
      for (unsigned int i = 0; i < n; ++i) {
        ms.push_back(Record::Member("m" + str::from(i), stored(depth - 1)));
      }
      return Record::make(ms);
    }
    case 5: {
      Variant::Members ms;
      const unsigned int n = 1 + next() % 4;
      for (unsigned int i = 0; i < n; ++i) {
        ms.push_back(Variant::Member("c" + str::from(i), stored(depth - 1), i));
      }
      return Variant::make(ms);
    }
    case 6:
      return Recursive::make("x", sumtype(primty("unit"), tuplety(list(stored(depth - 1), TVar::make("x")))));
    case 7:
      return TApp::make(TAbs::make(str::strings("a"), arrayty(TVar::make("a"))), list(stored(depth - 1)));
    case 8:
      return Prim::make("named" + str::from(next() % 5), stored(depth - 1));
    }
  }

  void dec(const bytes& bs) {
    this->out << "(dec " << hex(bs) << " " << outcome(bs) << " " << reflectOutcome(bs) << ")\n";
  }

  void type(const MonoTypePtr& t) {
    bytes bs;
    try {
      encode(t, &bs);
    } catch (std::exception&) {
      return;
    }
    if (!this->seen.insert(hex(bs)).second) {
      return;
    }
    this->out << "(enc " << hex(bs) << " " << reflectRewrites(bs) << ")\n";
    dec(bs);

    // cut short: at every length of a short description, and at some of a long one
    const size_t step = bs.size() <= 96 ? 1 : 1 + bs.size() / 48;
    for (size_t n = 0; n < bs.size(); n += step) {
      dec(bytes(bs.begin(), bs.begin() + static_cast<std::ptrdiff_t>(n)));
    }

    // one byte changed
    const size_t changes = bs.size() <= 48 ? bs.size() : 48;
    for (size_t k = 0; k < changes; ++k) {
      bytes m = bs;
      const size_t at = bs.size() <= 48 ? k : next() % bs.size();
      // (a small change to a count or a tag as often as an arbitrary one)
      m[at] = (k % 2 == 0) ? static_cast<unsigned char>(m[at] + 1 + next() % 3) : static_cast<unsigned char>(next());
      if (m != bs) {
        dec(m);
      }
    }

    // one length or count changed: all of them in a short description, and
    // some, spread through it, in a long one
    std::vector<Field> fs;
    size_t end = 0;
    if (!typeAt(bs, &end, &fs) || end != bs.size()) {
      return;
    }
    const size_t fstep = fs.size() <= 12 ? 1 : 1 + fs.size() / 12;
    for (size_t f = next() % fstep; f < fs.size(); f += fstep) {
      uint64_t v = 0;
      std::memcpy(&v, bs.data() + fs[f].at, 8);
      const uint64_t rest = bs.size() - (fs[f].at + 8);
      std::set<uint64_t> vs = { 0, 1, v - 1, v + 1, v + 3, ~uint64_t(0), uint64_t(1) << 63,
                                rest / fs[f].unit, rest / fs[f].unit + 1, rest, rest + 1 };
      vs.erase(v);
      for (uint64_t nv : vs) {
        bytes m = bs;
        std::memcpy(m.data() + fs[f].at, &nv, 8);
        dec(m);
        ++this->fieldChanges;
      }
    }
  }
};

} // namespace

TEST(LeanTypeCodec, Written) {
  const char* path = std::getenv("HOBBES_LEAN_TYPECODEC");
  if (path == nullptr || *path == '\0') {
    return;
  }
  Writer w;
  w.out.open(path);
  EXPECT_TRUE(static_cast<bool>(w.out));

  for (const auto& t : madeTypes()) {
    w.type(t);
  }

  for (unsigned int i = 0; i < 300; ++i) {
    w.type(w.stored(1 + i % 4));
  }

  cc c;
  for (const auto& vn : c.typeEnv()->boundVariables()) {
    try {
      w.type(c.typeEnv()->lookup(vn)->instantiate()->monoType());
    } catch (std::exception&) {
      // (a name with no type to write)
    }
  }
  w.out.flush();
  EXPECT_TRUE(static_cast<bool>(w.out));
  // (the lengths and counts were found: the walk above reads what encode writes)
  EXPECT_TRUE(w.fieldChanges > 10000);
}
