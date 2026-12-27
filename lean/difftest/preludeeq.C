/*
 * The group LeanPreludeEq: has the model of '===' in the prelude
 * (lean/HobbesCore/PreludeEq.lean) checked against the compiler's.
 *
 * With HOBBES_LEAN_PRELUDEEQ naming a file, it makes types at random out
 * of int, variants, tuples and arrays, and pairs of values of each (the
 * second often the first, or the first with something in it changed),
 * compares each pair with '===', and writes
 *
 *   eq RESULT VALUE | VALUE
 *
 * RESULT is 1 if they were equal. A value is 'L' and a number,
 * '( C CTOR VALUE )', '( R VALUE... )' for a tuple or '( A VALUE... )' for
 * an array.
 *
 * 'difftest --preludeeq' has the model compare each pair.
 */
#include <hobbes/hobbes.H>
#include "test.H"

#include <cstdlib>
#include <fstream>
#include <string>
#include <vector>

using namespace hobbes;

namespace {

struct Ty {
  int             kind = 0; // 0: int, 1: variant, 2: tuple, 3: array
  std::vector<Ty> parts;
};

struct Val {
  unsigned int     n = 0; // the number, or the constructor
  std::vector<Val> kids;
};

struct Maker {
  unsigned int rnd = 24680;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }

  Ty type(unsigned int depth) {
    Ty t;
    const unsigned int k = depth == 0 ? 0 : next() % 6;
    if (k == 3 || k == 4) {
      t.kind = k == 3 ? 1 : 2;
      const unsigned int n = 2 + next() % 2;
      for (unsigned int i = 0; i < n; ++i) { t.parts.push_back(type(depth - 1)); }
    } else if (k == 5) {
      t.kind = 3;
      t.parts.push_back(type(depth - 1));
    }
    return t;
  }

  static std::string text(const Ty& t) {
    if (t.kind == 0) { return "int"; }
    if (t.kind == 3) { return "[" + text(t.parts[0]) + "]"; }
    std::string s = t.kind == 1 ? "|" : "(";
    for (size_t i = 0; i < t.parts.size(); ++i) {
      if (i > 0) { s += t.kind == 1 ? ", " : " * "; }
      if (t.kind == 1) { s += "c" + str::from(i) + ":"; }
      s += text(t.parts[i]);
    }
    return s + (t.kind == 1 ? "|" : ")");
  }

  Val value(const Ty& t) {
    Val v;
    if (t.kind == 0) {
      v.n = next() % 3;
    } else if (t.kind == 1) {
      v.n = next() % t.parts.size();
      v.kids.push_back(value(t.parts[v.n]));
    } else if (t.kind == 2) {
      for (const auto& pt : t.parts) { v.kids.push_back(value(pt)); }
    } else {
      const unsigned int n = next() % 4;
      for (unsigned int i = 0; i < n; ++i) { v.kids.push_back(value(t.parts[0])); }
    }
    return v;
  }

  // the value with, now and then, a part of it made again
  Val changed(const Ty& t, const Val& v) {
    if (next() % 6 == 0) { return value(t); }
    Val r = v;
    if (t.kind == 1) {
      r.kids[0] = changed(t.parts[v.n], v.kids[0]);
    } else if (t.kind == 2) {
      for (size_t i = 0; i < t.parts.size(); ++i) { r.kids[i] = changed(t.parts[i], v.kids[i]); }
    } else if (t.kind == 3) {
      for (auto& k : r.kids) { k = changed(t.parts[0], k); }
    }
    return r;
  }

  static void write(const Ty& t, const Val& v, std::string* hob, std::string* lean) {
    if (t.kind == 0) {
      *hob += str::from(v.n); *lean += "L" + str::from(v.n);
    } else if (t.kind == 1) {
      *hob += "(|c" + str::from(v.n) + "="; *lean += "( C " + str::from(v.n) + " ";
      write(t.parts[v.n], v.kids[0], hob, lean);
      *hob += "| :: " + text(t) + ")"; *lean += " )";
    } else {
      *hob += t.kind == 2 ? "(" : "(["; *lean += t.kind == 2 ? "( R" : "( A";
      for (size_t i = 0; i < v.kids.size(); ++i) {
        if (i > 0) { *hob += ", "; }
        *lean += " ";
        write(t.kind == 2 ? t.parts[i] : t.parts[0], v.kids[i], hob, lean);
      }
      *hob += t.kind == 2 ? ")" : ("] :: " + text(t) + ")"); *lean += " )";
    }
  }
};

} // namespace

TEST(LeanPreludeEq, Written) {
  const char* path = std::getenv("HOBBES_LEAN_PRELUDEEQ");
  if (path == nullptr || *path == '\0') {
    return;
  }
  std::ofstream out(path);
  EXPECT_TRUE(static_cast<bool>(out));

  cc    c;
  Maker m;
  for (unsigned int id = 0; id < 300; ++id) {
    const Ty t = m.type(1 + m.next() % 3);

    std::string hobPairs;
    std::vector<std::string> lines;
    for (unsigned int k = 0; k < 20; ++k) {
      const Val x = m.value(t);
      const Val y = (k % 5 == 0) ? m.value(t) : (k % 5 == 1) ? x : m.changed(t, x);
      std::string hx, lx, hy, ly;
      Maker::write(t, x, &hx, &lx);
      Maker::write(t, y, &hy, &ly);
      hobPairs += std::string(k > 0 ? ", " : "") + "(" + hx + ", " + hy + ")";
      lines.push_back(lx + " | " + ly);
    }

    const std::string expr = "map(\\p. if (p.0 === p.1) then 1 else 0, [" + hobPairs + "])";
    const array<int>* results = nullptr;
    try {
      results = c.compileFn<const array<int>*()>(expr)();
    } catch (std::exception& ex) {
      std::cout << expr << "\n" << ex.what() << std::endl;
      EXPECT_TRUE(false);
      continue;
    }
    EXPECT_EQ(results->size, lines.size());
    for (size_t k = 0; k < lines.size(); ++k) {
      out << "eq " << results->data[k] << " " << lines[k] << "\n";
    }
    resetMemoryPool();
  }
  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
}
