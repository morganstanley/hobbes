/*
 * The group LeanHogWire: has the model of what hog asks of a statement's type
 * (lean/HobbesCore/HogWire.lean) checked against checkStatementType and
 * checkWireType (bin/hog/session.C), sizeOf, and CompileCost
 * (bin/hog/typecost.C).
 *
 * With HOBBES_LEAN_HOGWIRE naming a file, it makes types by hand and at
 * random (records, variants with one large constructor, arrays of arrays,
 * fixed-length arrays of great length, type-level numbers, arrays nested
 * about as deep as a description can be), and writes for each a line
 *
 *   T SHAPE STATEMENT WIRE SIZE COST COMPRESSED
 *
 * SHAPE is the type as the model has it: 'u' for unit, 'p0' to 'p8' for
 * bool, char, byte, short, int, float, long, double and int128, '(l,N)' for
 * the number N, '(a,SHAPE)' for an array, '(f,N,SHAPE)' for a fixed-length
 * array, and '(r,NAME,SHAPE,...)' and '(v,NAME,SHAPE,...)' for a record and a
 * variant (a name written 'B~N' is B and then 'x' up to N bytes). STATEMENT is
 * 'ok' or 'no' as checkStatementType accepts the type; WIRE is 'ok' or why
 * checkWireType refuses it ('deep', 'novalue', 'nothing', 'large', or 'other'
 * where the compiler has no layout for the type); SIZE is sizeOf, and COST and
 * COMPRESSED what CompileCost has for the type as the one statement of a
 * session, without and with compression models ('-' where there is none).
 *
 * It then has CompileCost add up sessions of such types, and writes for each
 *
 *   S LIMIT c|r BYTES:SHAPE ... = ok UNITS
 *   S LIMIT c|r BYTES:SHAPE ... = refused K d|t
 *
 * with the bytes of each statement's description, and the units of an
 * accepted session or the statement refused (for its description or its type).
 *
 * 'difftest --hogwire' has the model do the same and compares.
 */
#include <hobbes/hobbes.H>
#include <hobbes/lang/type.H>
#include "test.H"
#include "../../bin/hog/session.H"
#include "../../bin/hog/typecost.H"

#include <cstdlib>
#include <fstream>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

using namespace hobbes;

namespace {

using Made = std::pair<MonoTypePtr, std::string>;

std::string name(const std::string& base, size_t bytes) {
  return bytes > base.size() ? base + std::string(bytes - base.size(), 'x') : base;
}
std::string nameShape(const std::string& base, size_t bytes) {
  return bytes > base.size() ? base + "~" + str::from(bytes) : base;
}

Made mkPrim(unsigned int p) {
  static const char* prims[] = { "bool", "char", "byte", "short", "int", "float", "long", "double", "int128" };
  return Made(primty(prims[p]), "p" + str::from(p));
}
Made mkUnit() { return Made(primty("unit"), "u"); }
Made mkLit(long n) { return Made(TLong::make(n), "(l," + str::from(n) + ")"); }
Made mkArr(const Made& e) { return Made(arrayty(e.first), "(a," + e.second + ")"); }
Made mkFarr(const Made& e, long n) {
  return Made(FixedArray::make(e.first, TLong::make(n)), "(f," + str::from(n) + "," + e.second + ")");
}
Made mkRecord(const std::vector<std::pair<std::string, Made>>& ms, size_t nameBytes = 0) {
  Record::Members rms;
  std::string     s = "(r";
  for (const auto& m : ms) {
    rms.push_back(Record::Member(name(m.first, nameBytes), m.second.first));
    s += "," + nameShape(m.first, nameBytes) + "," + m.second.second;
  }
  return Made(Record::make(rms), s + ")");
}
Made mkVariant(const std::vector<std::pair<std::string, Made>>& ms, size_t nameBytes = 0) {
  Variant::Members vms;
  std::string      s = "(v";
  for (const auto& m : ms) {
    vms.push_back(Variant::Member(name(m.first, nameBytes), m.second.first, static_cast<unsigned int>(vms.size())));
    s += "," + nameShape(m.first, nameBytes) + "," + m.second.second;
  }
  return Made(Variant::make(vms), s + ")");
}

struct Maker {
  unsigned int rnd = 97531;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }

  long length() {
    static const long some[] = { 0, 1, 2, 3, 7, 100, 4096, 65500, 1L << 20, 1L << 28, 1L << 33 };
    return next() % 4 == 0 ? 65560 + next() % 120 : some[next() % 11];
  }

  std::vector<std::pair<std::string, Made>> members(unsigned int depth, const char* pfx, bool units) {
    std::vector<std::pair<std::string, Made>> ms;
    const unsigned int n = units ? 1 + next() % 90 : 1 + next() % 5;
    for (unsigned int i = 0; i < n; ++i) {
      const std::string nm = (next() % 60 == 0 ? ".p" : pfx) + str::from(i);
      ms.push_back(std::make_pair(nm, units ? (next() % 3 == 0 ? mkFarr(mkPrim(4), 0) : mkUnit()) : type(depth - 1)));
    }
    return ms;
  }

  Made type(unsigned int depth) {
    const unsigned int k = depth == 0 ? next() % 4 : next() % 13;
    switch (k) {
    case 0: case 1: case 2: default: return mkPrim(next() % 9);
    case 3:  return mkUnit();
    case 4:  return mkArr(type(depth - 1));
    case 5:  return mkArr(next() % 3 == 0 ? mkLit(next() % 4) : type(depth - 1));
    case 6:  return mkFarr(type(depth - 1), length());
    case 7:  return mkFarr(mkPrim(next() % 3), length());
    case 8: case 9: return mkRecord(members(depth, "m", false), next() % 12 == 0 ? 600 + next() % 3000 : 0);
    case 10: return mkVariant(members(depth, "c", false), next() % 12 == 0 ? 600 + next() % 3000 : 0);
    case 11: return mkVariant({{"big", mkFarr(mkPrim(1), length())}, {"small", type(depth - 1)}});
    case 12: return mkVariant(members(depth, "e", true), next() % 4 == 0 ? 200 + next() % 400 : 0);
    }
  }
};

// why a check refused a type, as the model names it
std::string refusal(const std::string& why) {
  if (why.find("nested too deeply") != std::string::npos) { return "deep"; }
  if (why.find("isn't the type of a value") != std::string::npos) { return "novalue"; }
  if (why.find("elements that have no data") != std::string::npos) { return "nothing"; }
  if (why.find("far more memory") != std::string::npos) { return "large"; }
  return "other";
}

std::string costOf(const MonoTypePtr& t, bool compressed) {
  try {
    hog::CompileCost c(uint64_t{1} << 62, compressed);
    c.addStatement("s", t);
    return str::from(c.units());
  } catch (const std::exception&) {
    return "-";
  }
}

// writes the line for a type, and says whether the compiler has a layout and a cost for it
bool writeType(std::ostream& out, const Made& t) {
  std::string stmt = "ok", wire = "ok", size = "-";
  try { hog::checkStatementType("s", t.first); } catch (const std::exception&) { stmt = "no"; }
  try { hog::checkWireType("s", t.first); } catch (const std::exception& ex) { wire = refusal(ex.what()); }
  try { size = str::from(sizeOf(t.first)); } catch (const std::exception&) { }
  const std::string cost = costOf(t.first, false), compressed = costOf(t.first, true);
  out << "T " << t.second << " " << stmt << " " << wire << " " << size << " " << cost << " " << compressed << "\n";
  return wire != "other" && size != "-" && cost != "-" && compressed != "-";
}

void writeSession(std::ostream& out, uint64_t limit, bool compressed, const std::vector<std::pair<size_t, Made>>& stmts) {
  out << "S " << limit << " " << (compressed ? "c" : "r");
  for (const auto& s : stmts) {
    out << " " << s.first << ":" << s.second.second;
  }
  hog::CompileCost c(limit, compressed);
  for (size_t k = 0; k < stmts.size(); ++k) {
    try {
      c.addDescription("s", stmts[k].first);
    } catch (const std::exception&) {
      out << " = refused " << k << " d\n";
      return;
    }
    try {
      c.addStatement("s", stmts[k].second.first);
    } catch (const std::exception&) {
      out << " = refused " << k << " t\n";
      return;
    }
  }
  out << " = ok " << c.units() << "\n";
}

}

TEST(LeanHogWire, Written) {
  const char* path = std::getenv("HOBBES_LEAN_HOGWIRE");
  if (path == nullptr) {
    return;
  }
  std::ofstream out(path);
  EXPECT_TRUE(static_cast<bool>(out));

  std::vector<Made> pool;
  auto keep = [&](const Made& t) { if (writeType(out, t)) { pool.push_back(t); } };

  // by hand: what has no data, what isn't a value, and a variant with one
  // constructor at and either side of the most memory that its bytes allow
  keep(mkUnit());
  keep(mkLit(5));
  keep(mkArr(mkUnit()));
  keep(mkArr(mkLit(0)));
  keep(mkArr(mkFarr(mkPrim(4), 0)));
  keep(mkArr(mkRecord({{"a", mkUnit()}})));
  keep(mkFarr(mkUnit(), 1L << 40));
  keep(mkFarr(mkPrim(1), 1L << 31));
  keep(mkFarr(mkFarr(mkPrim(1), 1L << 20), 1L << 11));
  keep(mkArr(mkArr(mkArr(mkPrim(6)))));
  for (long n = 65590; n <= 65600; ++n) {
    keep(mkVariant({{"big", mkFarr(mkPrim(1), n)}, {"none", mkUnit()}}));
    keep(mkVariant({{"big", mkFarr(mkPrim(1), n + 64)}, {"some", mkPrim(4)}}));
    keep(mkArr(mkVariant({{"big", mkFarr(mkPrim(1), n)}, {"none", mkUnit()}})));
    keep(mkRecord({{"n", mkPrim(4)}, {"v", mkVariant({{"big", mkFarr(mkPrim(1), n + 64)}, {"none", mkUnit()}})}}));
    keep(mkFarr(mkVariant({{"big", mkFarr(mkPrim(1), n)}, {"none", mkUnit()}}), 2));
    keep(mkVariant({{"in", mkVariant({{"big", mkFarr(mkPrim(1), n)}, {"none", mkUnit()}})}, {"none", mkUnit()}}));
  }

  // arrays nested about as deep as the decoder allows
  for (unsigned int depth : {1990u, 1998u, 1999u, 2000u, 2001u, 2040u}) {
    Made t = mkPrim(4);
    for (unsigned int i = 0; i < depth; ++i) {
      t = mkArr(t);
    }
    writeType(out, t);
  }

  Maker  m;
  size_t unmade = 0;
  for (unsigned int i = 0; i < 4000; ++i) {
    try {
      keep(m.type(1 + m.next() % 4));
    } catch (const std::exception&) {
      // (a type the compiler will not make: a record too large to lay out)
      ++unmade;
    }
  }
  EXPECT_TRUE(unmade < 2000);

  // sessions: some with limits that few statements pass, some with the default
  for (unsigned int i = 0; i < 600; ++i) {
    std::vector<std::pair<size_t, Made>> stmts;
    const unsigned int n = 1 + m.next() % (i % 10 == 0 ? 60 : 8);
    for (unsigned int k = 0; k < n; ++k) {
      stmts.push_back(std::make_pair(m.next() % 3 == 0 ? m.next() % 6000 : m.next() % 200, pool[m.next() % pool.size()]));
    }
    const uint64_t limit = i % 3 == 0 ? hog::defaultMaxSessionCost : 5 + m.next() % (i % 3 == 1 ? 60 : 1500);
    writeSession(out, limit, m.next() % 2 == 0, stmts);
  }
  // (many statements: what each adds grows with how many there are)
  for (uint64_t limit : {uint64_t{3000}, uint64_t{5000}, hog::defaultMaxSessionCost}) {
    writeSession(out, limit, false, std::vector<std::pair<size_t, Made>>(2500, std::make_pair(size_t{40}, mkPrim(4))));
  }
}
