/*
 * The group LeanLayout: has the model's layout of a type
 * (lean/HobbesCore/Layout.lean) checked against sizeOf and alignment
 * (lang/type.C).
 *
 * With HOBBES_LEAN_LAYOUT naming a file, it makes types at random out of the
 * primitive types, arrays, fixed-length arrays, records and variants, and
 * writes for each a line
 *
 *   SHAPE SIZE ALIGNMENT OFFSETS
 *
 * SHAPE is the type as the model has it: 'u' for unit, 'p0' to 'p4' for a
 * primitive type of 1 to 16 bytes, 'ptr' for an array, '(f N SHAPE)' for a
 * fixed-length array, '(r SHAPE ...)' for a record and '(v SHAPE ...)' for a
 * variant (with no spaces: the parts are separated by commas). OFFSETS is
 * the offset of each member of a record, separated by commas, the offset of
 * the payload of a variant, or '-'.
 *
 * It then writes such a line for each of some structs declared here with
 * DEFINE_STRUCT, where the numbers are the C++ compiler's: sizeof, alignof
 * and offsetof.
 *
 * 'difftest --layout' has the model lay each out and compares.
 */
#include <hobbes/hobbes.H>
#include <hobbes/lang/type.H>
#include "test.H"

#include <cstdlib>
#include <fstream>
#include <string>

using namespace hobbes;

namespace {

struct Maker {
  unsigned int rnd = 2468;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }

  // a type, and its shape written into *shape
  MonoTypePtr type(unsigned int depth, std::string* shape) {
    static const char* prims[] = { "bool", "char", "byte", "short", "int", "float", "long", "double", "int128" };
    static const char* shapes[] = { "p0",  "p0",   "p0",   "p1",    "p2",  "p2",    "p3",   "p3",     "p4" };

    const unsigned int k = depth == 0 ? next() % 3 : next() % 8;
    switch (k) {
    case 0: case 1: default: {
        const unsigned int p = next() % 9;
        *shape += shapes[p];
        return primty(prims[p]);
      }
    case 2:
      *shape += "u";
      return primty("unit");
    case 3:
      *shape += "ptr";
      return arrayty(primty("int"));
    case 4: {
        const unsigned int n = next() % 5;
        *shape += "(f," + str::from(n) + ",";
        MonoTypePtr e = type(depth - 1, shape);
        *shape += ")";
        return FixedArray::make(e, TLong::make(static_cast<long>(n)));
      }
    case 5: case 6: {
        Record::Members ms;
        const unsigned int n = 1 + next() % 5;
        *shape += "(r";
        for (unsigned int i = 0; i < n; ++i) {
          *shape += ",";
          ms.push_back(Record::Member("m" + str::from(i), type(depth - 1, shape)));
        }
        *shape += ")";
        return Record::make(ms);
      }
    case 7: {
        Variant::Members ms;
        const unsigned int n = 1 + next() % 4;
        *shape += "(v";
        for (unsigned int i = 0; i < n; ++i) {
          *shape += ",";
          ms.push_back(Variant::Member("c" + str::from(i), type(depth - 1, shape), i));
        }
        *shape += ")";
        return Variant::make(ms);
      }
    }
  }
};

// the shape of a type made from a C++ type
std::string shapeOf(const MonoTypePtr& t) {
  if (const Prim* p = is<Prim>(t)) {
    const std::string& n = p->name();
    if (n == "unit") { return "u"; }
    if (n == "bool" || n == "char" || n == "byte") { return "p0"; }
    if (n == "short") { return "p1"; }
    if (n == "int" || n == "float") { return "p2"; }
    if (n == "long" || n == "double") { return "p3"; }
    if (n == "int128") { return "p4"; }
  } else if (is<Array>(t) != nullptr) {
    return "ptr";
  } else if (const FixedArray* fa = is<FixedArray>(t)) {
    if (const TLong* n = is<TLong>(fa->length())) {
      return "(f," + str::from(n->value()) + "," + shapeOf(fa->type()) + ")";
    }
  } else if (const Record* r = is<Record>(t)) {
    std::string s = "(r";
    for (const auto& m : r->members()) { s += "," + shapeOf(m.type); }
    return s + ")";
  } else if (const Variant* v = is<Variant>(t)) {
    std::string s = "(v";
    for (const auto& m : v->members()) { s += "," + shapeOf(m.type); }
    return s + ")";
  }
  throw std::runtime_error("no shape for " + show(t));
}

// structs for C++ to lay out
using Short3   = std::array<short, 3>;
using Long2    = std::array<long, 2>;
using CharLong = std::pair<char, long>;
using IntOrChar     = variant<int, char>;
using DoubleOrShort = variant<double, short>;

DEFINE_STRUCT(LA, (char, a), (long, b), (short, c));
DEFINE_STRUCT(LB, (int, a), (LA, b), (bool, c), (double, d));
DEFINE_STRUCT(LC, (char, a), (Short3, b), (char, c), (Long2, d), (float, e));
DEFINE_STRUCT(LD, (int128_t, a), (char, b));
DEFINE_STRUCT(LE, (char, a), (int128_t, b), (int, c));
DEFINE_STRUCT(LF, (IntOrChar, v), (char, c));
DEFINE_STRUCT(LG, (char, c), (DoubleOrShort, v), (short, s));
DEFINE_STRUCT(LH, (const array<int>*, xs), (char, c), (const array<char>*, s));
DEFINE_STRUCT(LI, (char, c), (CharLong, p), (LD, d), (short, s));
DEFINE_STRUCT(LJ, (int, a), (LE, e), (bool, b));
DEFINE_STRUCT(LK, (bool, a), (bool, b), (bool, c));
DEFINE_STRUCT(LL, (LK, k), (int, a), (LK, k2), (LB, b), (char, c));

// a line for a struct, from its type and what C++ says of it
template <typename T>
  void structLine(std::ostream& out, cc& c, const std::vector<size_t>& offsets) {
    MonoTypePtr t = lift<T, true>::type(c);
    out << shapeOf(t) << " " << sizeof(T) << " " << alignof(T) << " ";
    for (size_t i = 0; i < offsets.size(); ++i) {
      out << (i == 0 ? "" : ",") << offsets[i];
    }
    out << "\n";
  }

} // namespace

TEST(LeanLayout, Written) {
  const char* path = std::getenv("HOBBES_LEAN_LAYOUT");
  if (path == nullptr || *path == '\0') {
    return;
  }
  std::ofstream out(path);
  EXPECT_TRUE(static_cast<bool>(out));

  Maker m;
  for (unsigned int i = 0; i < 4000; ++i) {
    std::string shape;
    MonoTypePtr t = m.type(1 + i % 4, &shape);

    std::string offsets;
    if (const Record* r = is<Record>(t)) {
      for (const auto& mem : r->members()) {
        offsets += (offsets.empty() ? "" : ",") + str::from(mem.offset);
      }
    } else if (const Variant* v = is<Variant>(t)) {
      offsets = str::from(v->payloadOffset());
    }
    if (offsets.empty()) {
      offsets = "-";
    }
    out << shape << " " << sizeOf(t) << " " << alignment(t) << " " << offsets << "\n";
  }

  // what the C++ compiler made of some structs: the model, given only the
  // members' types, has to arrive at the same size, alignment and offsets
  cc c;
  structLine<LA>(out, c, { offsetof(LA, a), offsetof(LA, b), offsetof(LA, c) });
  structLine<LB>(out, c, { offsetof(LB, a), offsetof(LB, b), offsetof(LB, c), offsetof(LB, d) });
  structLine<LC>(out, c, { offsetof(LC, a), offsetof(LC, b), offsetof(LC, c), offsetof(LC, d), offsetof(LC, e) });
  structLine<LD>(out, c, { offsetof(LD, a), offsetof(LD, b) });
  structLine<LE>(out, c, { offsetof(LE, a), offsetof(LE, b), offsetof(LE, c) });
  structLine<LF>(out, c, { offsetof(LF, v), offsetof(LF, c) });
  structLine<LG>(out, c, { offsetof(LG, c), offsetof(LG, v), offsetof(LG, s) });
  structLine<LH>(out, c, { offsetof(LH, xs), offsetof(LH, c), offsetof(LH, s) });
  structLine<LI>(out, c, { offsetof(LI, c), offsetof(LI, p), offsetof(LI, d), offsetof(LI, s) });
  structLine<LJ>(out, c, { offsetof(LJ, a), offsetof(LJ, e), offsetof(LJ, b) });
  structLine<LK>(out, c, { offsetof(LK, a), offsetof(LK, b), offsetof(LK, c) });
  structLine<LL>(out, c, { offsetof(LL, k), offsetof(LL, a), offsetof(LL, k2), offsetof(LL, b), offsetof(LL, c) });
  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
}
