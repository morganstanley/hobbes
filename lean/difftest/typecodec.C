/*
 * The group LeanTypeCodec: has the model's reader of a type's description
 * (lean/HobbesCore/TypeCodec.lean) checked against decode (lang/type.C).
 *
 * With HOBBES_LEAN_TYPECODEC naming a file, it writes there
 *
 *   (enc HEX)
 *
 * for the bytes encode gives each of a set of types: types made here to have
 * every kind of type among them, and the type of everything the prelude
 * binds. After each come the same bytes cut short and with one byte changed,
 * with what decode made of them:
 *
 *   (dec HEX ok|truncated|malformed|deep|refused)
 *
 * 'refused' is any error but the three the reading of bytes itself gives:
 * a description that was read, and then turned down for what it says.
 *
 * 'difftest --typecodec' has the model read each. It has to read an (enc ...)
 * and write the same bytes for what it read, and it has to make of a
 * (dec ...) what decode did, unless that was 'refused'.
 */
#include <hobbes/hobbes.H>
#include <hobbes/lang/type.H>
#include "test.H"

#include <cstdlib>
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

struct Writer {
  std::ofstream      out;
  std::set<std::string> seen;
  unsigned int       rnd = 12345;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }

  void dec(const bytes& bs) {
    this->out << "(dec " << hex(bs) << " " << outcome(bs) << ")\n";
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
    this->out << "(enc " << hex(bs) << ")\n";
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
}
