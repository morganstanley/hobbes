/*
 * The group LeanExprCodec: has the model's reader of an expression's bytes
 * (lean/HobbesCore/ExprCodec.lean) checked against decode (lang/expr.C).
 *
 * With HOBBES_LEAN_EXPRCODEC naming a file, it writes there
 *
 *   (enc HEX)
 *
 * for the bytes encode gives each of a set of expressions: source text read
 * by a compiler, as it is read and as it is after its types are inferred,
 * and expressions made here at random to have every kind of expression
 * among them, with and without types on them. After each come the same
 * bytes, the bytes cut short and with one byte changed, and with one of the
 * lengths and counts in them changed (to 0, to 1, to one less and one more
 * than it was, to 2^31, 2^63 and the largest number, and to what would take
 * the read just to the end of the buffer and one past it), with what decode
 * made of them (and, at the end, of expressions and types nested just to the
 * limit on nesting and just past it):
 *
 *   (dec HEX ok same|HEX)
 *   (dec HEX truncated|malformed|deep|refused)
 *
 * After 'ok' are the bytes encode writes for what was read ('same' if they
 * are the bytes read). 'truncated' is a read or a count the bytes left have
 * no room for, 'malformed' a refusal of what a tag, a flag or a count says,
 * 'deep' the limit on nesting, and 'refused' any other error.
 *
 * 'difftest --exprcodec' has the model read each buffer and compares.
 */
#include <hobbes/hobbes.H>
#include <hobbes/lang/expr.H>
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

using bytes = std::vector<uint8_t>;

std::string hex(const bytes& bs) {
  static const char* ds = "0123456789abcdef";
  std::string r;
  r.reserve(bs.size() * 2);
  for (uint8_t b : bs) {
    r.push_back(ds[b >> 4]);
    r.push_back(ds[b & 0x0f]);
  }
  return r;
}

bool startsWith(const std::string& s, const char* p) {
  return s.compare(0, std::char_traits<char>::length(p), p) == 0;
}

std::string outcome(const bytes& bs) {
  ExprPtr e;
  try {
    decode(bs, &e);
  } catch (std::exception& ex) {
    const std::string m = ex.what();
    for (const char* p : { "Truncated input decoding", "Encoded data is truncated", "Encoded type information is truncated" }) {
      if (startsWith(m, p)) { return "truncated"; }
    }
    for (const char* p : { "Invalid boolean value", "Internal error, cannot switch on unknown expression type",
                           "Invalid encoded switch expression", "Expected a primitive constant",
                           "Type data corrupted", "Malformed monotype encoding" }) {
      if (startsWith(m, p)) { return "malformed"; }
    }
    return startsWith(m, "Encoded data nests more than") ? "deep" : "refused";
  }
  bytes again;
  encode(e, &again);
  return "ok " + (again == bs ? std::string("same") : hex(again));
}

// Where the lengths and counts are in the bytes of an expression.
using Fields = std::vector<size_t>;

bool skip(const bytes& bs, size_t* n, size_t k) {
  if (bs.size() - *n < k) { return false; }
  *n += k;
  return true;
}

bool u64At(const bytes& bs, size_t* n, uint64_t* v, Fields* fs) {
  if (bs.size() - *n < 8) { return false; }
  std::memcpy(v, bs.data() + *n, 8);
  fs->push_back(*n);
  *n += 8;
  return true;
}

bool strAt(const bytes& bs, size_t* n, Fields* fs) {
  uint64_t sz = 0;
  return u64At(bs, n, &sz, fs) && skip(bs, n, sz);
}

bool exprAt(const bytes& bs, size_t* n, Fields* fs);

// a vector whose elements are 'strs' names and then 'exprs' expressions
bool vecAt(const bytes& bs, size_t* n, Fields* fs, unsigned int strs, unsigned int exprs) {
  uint64_t c = 0;
  if (!u64At(bs, n, &c, fs)) { return false; }
  for (uint64_t i = 0; i < c; ++i) {
    for (unsigned int k = 0; k < strs; ++k)  { if (!strAt(bs, n, fs))  { return false; } }
    for (unsigned int k = 0; k < exprs; ++k) { if (!exprAt(bs, n, fs)) { return false; } }
  }
  return true;
}

bool typeAt(const bytes& bs, size_t* n, Fields* fs) {
  uint64_t x = 0;
  return u64At(bs, n, &x, fs) && strAt(bs, n, fs);
}

bool exprAt(const bytes& bs, size_t* n, Fields* fs) {
  uint32_t tag = 0;
  if (bs.size() - *n < 4) { return false; }
  std::memcpy(&tag, bs.data() + *n, 4);
  *n += 4;
  bool ok = false;
  switch (tag) {
  case 0:                   ok = true; break;
  case 1: case 2: case 3:   ok = skip(bs, n, 1); break;
  case 4:                   ok = skip(bs, n, 2); break;
  case 5:                   ok = skip(bs, n, 4); break;
  case 6: case 8:           ok = skip(bs, n, 8); break;
  case 25:                  ok = skip(bs, n, 16); break;
  case 9:                   ok = strAt(bs, n, fs); break;
  case 10: case 24:         ok = strAt(bs, n, fs) && exprAt(bs, n, fs) && exprAt(bs, n, fs); break;
  case 11:                  ok = vecAt(bs, n, fs, 1, 1) && exprAt(bs, n, fs); break;
  case 12:                  ok = vecAt(bs, n, fs, 1, 0) && exprAt(bs, n, fs); break;
  case 13:                  ok = exprAt(bs, n, fs) && vecAt(bs, n, fs, 0, 1); break;
  case 14: case 18:         ok = exprAt(bs, n, fs) && exprAt(bs, n, fs); break;
  case 15:                  ok = vecAt(bs, n, fs, 0, 1); break;
  case 16:                  ok = strAt(bs, n, fs) && exprAt(bs, n, fs); break;
  case 17:                  ok = vecAt(bs, n, fs, 1, 1); break;
  case 19: case 20:
    ok = exprAt(bs, n, fs) && vecAt(bs, n, fs, tag == 19 ? 2 : 0, tag == 19 ? 1 : 2) && skip(bs, n, 1) &&
         (bs[*n - 1] == 0 || exprAt(bs, n, fs));
    break;
  case 21:                  ok = exprAt(bs, n, fs) && strAt(bs, n, fs); break;
  case 22:                  ok = exprAt(bs, n, fs) && typeAt(bs, n, fs); break;
  case 23:                  ok = exprAt(bs, n, fs); break;
  default:                  break;
  }
  return ok && skip(bs, n, 1) && (bs[*n - 1] == 0 || typeAt(bs, n, fs));
}

struct Writer {
  std::ofstream         out;
  size_t                written = 0;
  size_t                fieldChanges = 0;
  std::set<std::string> seen;
  unsigned int          rnd = 13579;
  LexicalAnnotation     la = LexicalAnnotation::null();

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }

  std::string name() {
    static const char* ns[] = { "", "x", "y", "f", ".f0", "a long name", "some" };
    return ns[next() % 7];
  }

  MonoTypePtr type() {
    switch (next() % 6) {
    case 0:  return primty("int");
    case 1:  return arrayty(primty("char"));
    case 2:  return functy(list(primty("int"), primty("double")), primty("bool"));
    case 3:  return tuplety(list(primty("long"), arrayty(primty("int"))));
    case 4:  return sumtype(primty("unit"), TVar::make("a"));
    default: return primty("unit");
    }
  }

  PrimitivePtr prim() {
    switch (next() % 10) {
    case 0:  return PrimitivePtr(new Unit(la));
    case 1:  return PrimitivePtr(new Bool(next() % 2 == 0, la));
    case 2:  return PrimitivePtr(new Char(static_cast<char>(next()), la));
    case 3:  return PrimitivePtr(new Byte(static_cast<unsigned char>(next()), la));
    case 4:  return PrimitivePtr(new Short(static_cast<short>(next()), la));
    case 5:  return PrimitivePtr(new Int(static_cast<int>(next()) - 9000, la));
    case 6:  return PrimitivePtr(new Long(static_cast<long>(next()) << (next() % 48), la));
    case 7:  return PrimitivePtr(new Int128(static_cast<int128_t>(next()) << (next() % 100), la));
    case 8:  return PrimitivePtr(new Float(static_cast<float>(next()) / 7.0f, la));
    default: return PrimitivePtr(new Double(static_cast<double>(next()) / 7.0, la));
    }
  }

  Exprs exprs(unsigned int depth) {
    Exprs es;
    for (unsigned int n = next() % 4; n > 0; --n) { es.push_back(made(depth)); }
    return es;
  }

  // an expression of any kind, some with a type on them
  ExprPtr made(unsigned int depth) {
    ExprPtr e = node(depth == 0 ? next() % 2 : next() % 18, depth == 0 ? 0 : depth - 1);
    if (next() % 4 == 0) { e->type(qualtype(type())); }
    return e;
  }

  ExprPtr node(unsigned int k, unsigned int d) {
    switch (k) {
    case 0:  return prim();
    case 1:  return ExprPtr(new Var(name(), la));
    case 2:  return ExprPtr(new Let(name(), made(d), made(d), la));
    case 3: case 4: {
      MkRecord::FieldDefs fs;
      for (unsigned int n = next() % 3; n > 0; --n) { fs.push_back(MkRecord::FieldDef(name(), made(d))); }
      return k == 3 ? ExprPtr(new LetRec(fs, made(d), la)) : ExprPtr(new MkRecord(fs, la));
    }
    case 5: {
      Fn::VarNames vns;
      for (unsigned int n = next() % 3; n > 0; --n) { vns.push_back(name()); }
      return ExprPtr(new Fn(vns, made(d), la));
    }
    case 6:  return ExprPtr(new App(made(d), exprs(d), la));
    case 7:  return ExprPtr(new Assign(made(d), made(d), la));
    case 8:  return ExprPtr(new MkArray(exprs(d), la));
    case 9:  return ExprPtr(new MkVariant(name(), made(d), la));
    case 10: return ExprPtr(new AIndex(made(d), made(d), la));
    case 11: {
      Case::Bindings bs;
      for (unsigned int n = next() % 3; n > 0; --n) { bs.push_back(Case::Binding(name(), name(), made(d))); }
      return next() % 2 == 0 ? ExprPtr(new Case(made(d), bs, la)) : ExprPtr(new Case(made(d), bs, made(d), la));
    }
    case 12: {
      Switch::Bindings bs;
      for (unsigned int n = 1 + next() % 3; n > 0; --n) {
        PrimitivePtr p = prim();
        if (next() % 3 == 0) { p->type(qualtype(type())); }
        bs.push_back(Switch::Binding(p, made(d)));
      }
      try {
        return next() % 2 == 0 ? ExprPtr(new Switch(made(d), bs, la)) : ExprPtr(new Switch(made(d), bs, made(d), la));
      } catch (std::exception&) {
        return prim(); // (cases that Switch does not take: not all there without a default, or one twice)
      }
    }
    case 13: return ExprPtr(new Proj(made(d), name(), la));
    case 14: return ExprPtr(new Assump(made(d), qualtype(type()), la));
    case 15: return ExprPtr(new Pack(made(d), la));
    case 16: return ExprPtr(new Unpack(name(), made(d), made(d), la));
    default: return ExprPtr(new Var(name(), la));
    }
  }

  void dec(const bytes& bs) {
    this->out << "(dec " << hex(bs) << " " << outcome(bs) << ")\n";
  }

  void expr(const ExprPtr& e) {
    bytes bs;
    try {
      encode(e, &bs);
    } catch (std::exception&) {
      return; // (a type with constraints, which encode does not write)
    }
    if (bs.size() > 4000 || !this->seen.insert(hex(bs)).second) {
      return;
    }
    ++this->written;
    this->out << "(enc " << hex(bs) << ")\n";
    dec(bs);

    // cut short: at every length of a short expression, and at some of a long one
    const size_t step = bs.size() <= 96 ? 1 : 1 + bs.size() / 48;
    for (size_t n = 0; n < bs.size(); n += step) {
      dec(bytes(bs.begin(), bs.begin() + static_cast<std::ptrdiff_t>(n)));
    }

    // one byte changed (a small change to a count or a tag as often as an arbitrary one)
    const size_t changes = bs.size() <= 48 ? bs.size() : 48;
    for (size_t k = 0; k < changes; ++k) {
      bytes m = bs;
      const size_t at = bs.size() <= 48 ? k : next() % bs.size();
      m[at] = (k % 2 == 0) ? static_cast<uint8_t>(m[at] + 1 + next() % 3) : static_cast<uint8_t>(next());
      if (m != bs) { dec(m); }
    }

    // one length or count changed: all of them in a short expression, and
    // some, spread through it, in a long one
    Fields fs;
    size_t end = 0;
    if (!exprAt(bs, &end, &fs) || end != bs.size()) {
      return;
    }
    const size_t fstep = fs.size() <= 12 ? 1 : 1 + fs.size() / 12;
    for (size_t f = next() % fstep; f < fs.size(); f += fstep) {
      uint64_t v = 0;
      std::memcpy(&v, bs.data() + fs[f], 8);
      const uint64_t rest = bs.size() - (fs[f] + 8);
      std::set<uint64_t> vs = { 0, 1, v - 1, v + 1, uint64_t(1) << 31, uint64_t(1) << 63, ~uint64_t(0), rest, rest + 1 };
      vs.erase(v);
      for (uint64_t nv : vs) {
        bytes m = bs;
        std::memcpy(m.data() + fs[f], &nv, 8);
        dec(m);
        ++this->fieldChanges;
      }
    }
  }
};

const char* sources[] = {
  "1+2", "\\x.x", "\\x y.x+y", "let x = 1 in x+1", "[1,2,3]", "[]", "{a=1,b=\"s\"}", "(1,2L,'c',3S,0Xff)",
  "if true then 1 else 2", "|some=1|", "x.f", "xs[0]", "(1::int)", "(x::[char])", "\"str\"", "()", "3.25",
  "match 1 2 with | 1 2 -> 1 | _ _ -> 2", "match x with | |some=y| -> y | _ -> 0", "case v of |a=x|->x |b=y|->y",
  "do { x = 1; return x }", "[x+1 | x <- [1,2,3], x > 1]", "map(\\x.x*2, [1..10])", "f(x)(y)", "f()",
  "let f = \\x.if x == 0 then 1 else x * f(x-1) in f(5)", "show(1)++show(2.5)", "{x=1}.x", "(1,2).0",
  "match (1,\"a\") with | (x,\"a\") -> x | _ -> 9", "x <- 2", "toClosure(\\x.x)", "size([1,2])", "'a'", "true",
  "match 3L with | 1L -> 'a' | 2L -> 'b' | _ -> 'c'", "\\(x,y).x", "let (a,b) = (1,2) in a+b", "newPrim()::int",
};

} // namespace

TEST(LeanExprCodec, Written) {
  const char* path = std::getenv("HOBBES_LEAN_EXPRCODEC");
  if (path == nullptr || *path == '\0') {
    return;
  }
  Writer w;
  w.out.open(path);
  EXPECT_TRUE(static_cast<bool>(w.out));

  cc c;
  for (const char* s : sources) {
    try {
      ExprPtr e = c.readExpr(s);
      w.expr(e);
      w.expr(c.unsweetenExpression(e));
    } catch (std::exception&) {
      // (text that is not read, or not typed: what was read of it is written)
    }
  }
  for (unsigned int i = 0; i < 400; ++i) {
    w.expr(w.made(i % 5));
  }

  // nested just to the limit and just past it: k packs around (), and () with
  // a type on it of an array k deep
  auto put = [](bytes* bs, uint64_t v, size_t n) {
    for (size_t i = 0; i < n; ++i) { bs->push_back(static_cast<uint8_t>(v >> (8 * i))); }
  };
  for (size_t k : { 1998u, 1999u, 2000u, 2001u }) {
    bytes packs, ty, typed;
    for (size_t i = 0; i < k; ++i) { put(&packs, Pack::type_case_id, 4); put(&ty, Array::type_case_id, 4); }
    put(&packs, Unit::type_case_id, 4);
    packs.insert(packs.end(), k + 1, 0);
    w.dec(packs);

    put(&ty, Prim::type_case_id, 4);
    put(&ty, 3, 8);
    ty.insert(ty.end(), { 'i', 'n', 't', 0 });
    put(&typed, Unit::type_case_id, 4);
    put(&typed, 1, 1);
    put(&typed, 0, 8);
    put(&typed, ty.size(), 8);
    typed.insert(typed.end(), ty.begin(), ty.end());
    w.dec(typed);
  }
  w.out.flush();
  EXPECT_TRUE(static_cast<bool>(w.out));
  // (expressions were written, and their lengths and counts found)
  EXPECT_TRUE(w.written > 300);
  EXPECT_TRUE(w.fieldChanges > 5000);
}
