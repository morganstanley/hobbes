/*
 * The group LeanMatch: has what a match means in the model
 * (lean/HobbesCore/Match.lean) checked against what the compiler makes of
 * the match.
 *
 * With HOBBES_LEAN_MATCH naming a file, it writes matches at random over
 * one to three values (numbers, text, variants, tuples and arrays, nested), compiles each
 * and runs it on some values, and writes
 *
 *   row ID GUARD RESULT PATTERN...
 *   case ID GUARDS RESULT VALUE...
 *
 * a line for each row of the match ID (GUARD is the number of its guard, or
 * '-') and a line for each run (GUARDS has bit i set if guard i held;
 * RESULT is the row the compiled match took). A pattern is '_', 'L' and a
 * number, '( C CTOR PATTERN )', '( R PATTERN... )' for a tuple or
 * '( A PATTERN... )' for an array, and for text, which is an array of its
 * characters' numbers; a value likewise.
 *
 * 'difftest --match' has the model say which row each run should take.
 *
 * HOBBES_LEAN_MATCH_COUNT and HOBBES_LEAN_MATCH_SEED give another number of
 * matches than 400, and another seed.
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
  int             kind = 0; // 0: int, 1: variant, 2: tuple, 3: array, 4: text
  std::vector<Ty> parts;
};

struct P {
  int            kind = 0; // 0: any, 1: literal, 2: constructor, 3: tuple, 4: array, 5: text
  unsigned int   n = 0;
  std::vector<P> kids;
};

struct Maker {
  unsigned int rnd = 86420;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }

  // a letter of a text: a, b or c, now and then the zero character
  char letter() { return next() % 8 == 0 ? '\0' : static_cast<char>('a' + next() % 3); }

  static std::string quoted(const std::string& txt) {
    std::string r = "\"";
    for (char ch : txt) { if (ch == '\0') { r += "\\0"; } else { r += ch; } }
    return r + "\"";
  }

  Ty type(unsigned int depth) {
    Ty t;
    const unsigned int k = depth == 0 ? (next() % 5 == 0 ? 6 : 0) : next() % 7;
    if (k == 3) {
      t.kind = 1;
      const unsigned int n = 2 + next() % 2;
      for (unsigned int i = 0; i < n; ++i) { t.parts.push_back(type(depth - 1)); }
    } else if (k == 4) {
      t.kind = 2;
      const unsigned int n = 2 + next() % 2;
      for (unsigned int i = 0; i < n; ++i) { t.parts.push_back(type(depth - 1)); }
    } else if (k == 5) {
      t.kind = 3;
      t.parts.push_back(type(depth - 1));
    } else if (k == 6) {
      t.kind = 4;
    }
    return t;
  }

  static std::string text(const Ty& t) {
    if (t.kind == 0) { return "int"; }
    if (t.kind == 3) { return "[" + text(t.parts[0]) + "]"; }
    if (t.kind == 4) { return "[char]"; }
    std::string s = t.kind == 1 ? "|" : "(";
    for (size_t i = 0; i < t.parts.size(); ++i) {
      if (i > 0) { s += t.kind == 1 ? ", " : " * "; }
      if (t.kind == 1) { s += "c" + str::from(i) + ":"; }
      s += text(t.parts[i]);
    }
    return s + (t.kind == 1 ? "|" : ")");
  }

  P pattern(const Ty& t) {
    P p;
    if (next() % 100 < 35) { return p; }
    if (t.kind == 0) {
      p.kind = 1;
      p.n    = next() % 3;
    } else if (t.kind == 1) {
      p.kind = 2;
      p.n    = next() % t.parts.size();
      p.kids.push_back(pattern(t.parts[p.n]));
    } else if (t.kind == 2) {
      p.kind = 3;
      for (const auto& pt : t.parts) { p.kids.push_back(pattern(pt)); }
    } else if (t.kind == 3) {
      p.kind = 4;
      const unsigned int n = next() % 4;
      for (unsigned int i = 0; i < n; ++i) { p.kids.push_back(pattern(t.parts[0])); }
    } else {
      // text: some letters, now and then more than fit in a word
      p.kind = 5;
      const unsigned int n = next() % 8 == 0 ? 7 + next() % 5 : next() % 4;
      for (unsigned int i = 0; i < n; ++i) { P ch; ch.kind = 1; ch.n = static_cast<unsigned char>(letter()); p.kids.push_back(ch); }
    }
    return p;
  }

  static void write(const P& p, std::string* hob, std::string* lean) {
    switch (p.kind) {
    case 0: *hob += "_"; *lean += "_"; break;
    case 1: *hob += str::from(p.n); *lean += "L" + str::from(p.n); break;
    case 2:
      *hob += "|c" + str::from(p.n) + "="; *lean += "( C " + str::from(p.n) + " ";
      write(p.kids[0], hob, lean);
      *hob += "|"; *lean += " )";
      break;
    case 5: {
      std::string txt;
      *lean += "( A";
      for (const auto& ch : p.kids) { txt += static_cast<char>(ch.n); *lean += " L" + str::from(ch.n); }
      *hob += quoted(txt); *lean += " )";
      break;
    }
    default:
      *hob += p.kind == 3 ? "(" : "["; *lean += p.kind == 3 ? "( R" : "( A";
      for (size_t i = 0; i < p.kids.size(); ++i) {
        if (i > 0) { *hob += ", "; }
        *lean += " ";
        write(p.kids[i], hob, lean);
      }
      *hob += p.kind == 3 ? ")" : "]"; *lean += " )";
      break;
    }
  }

  // a value of a type; if 'like' is given, usually one that it matches
  void value(const Ty& t, const P* like, std::string* hob, std::string* lean) {
    if (like != nullptr && (like->kind == 0 || next() % 5 == 0)) { like = nullptr; }
    if (t.kind == 0) {
      const unsigned int n = like != nullptr ? like->n : next() % 4;
      *hob += str::from(n); *lean += "L" + str::from(n);
    } else if (t.kind == 1) {
      const unsigned int c = like != nullptr ? like->n : next() % t.parts.size();
      *hob += "(|c" + str::from(c) + "="; *lean += "( C " + str::from(c) + " ";
      value(t.parts[c], (like != nullptr && like->n == c) ? &like->kids[0] : nullptr, hob, lean);
      *hob += "| :: " + text(t) + ")"; *lean += " )";
    } else if (t.kind == 2) {
      *hob += "("; *lean += "( R";
      for (size_t i = 0; i < t.parts.size(); ++i) {
        if (i > 0) { *hob += ", "; }
        *lean += " ";
        value(t.parts[i], like != nullptr ? &like->kids[i] : nullptr, hob, lean);
      }
      *hob += ")"; *lean += " )";
    } else if (t.kind == 4) {
      // the pattern's text, now and then with a letter changed, dropped or added
      std::string txt;
      if (like != nullptr) {
        for (const auto& ch : like->kids) { txt += static_cast<char>(ch.n); }
        const unsigned int how = next() % 8;
        if (how == 0 && !txt.empty()) { txt[next() % txt.size()] = letter(); }
        if (how == 1 && !txt.empty()) { txt.erase(txt.size() - 1); }
        if (how == 2) { txt += letter(); }
        if (how == 3) { txt += '\0'; }
      } else {
        const unsigned int n = next() % 4;
        for (unsigned int i = 0; i < n; ++i) { txt += letter(); }
      }
      *hob += quoted(txt); *lean += "( A";
      for (char ch : txt) { *lean += " L" + str::from(static_cast<unsigned int>(static_cast<unsigned char>(ch))); }
      *lean += " )";
    } else {
      // an array as long as the pattern's, now and then one longer or shorter
      size_t n = like != nullptr ? like->kids.size() : next() % 4;
      if (like != nullptr && next() % 6 == 0) { n = next() % 2 == 0 ? n + 1 : (n > 0 ? n - 1 : 0); }
      *hob += "(["; *lean += "( A";
      for (size_t i = 0; i < n; ++i) {
        if (i > 0) { *hob += ", "; }
        *lean += " ";
        value(t.parts[0], (like != nullptr && i < like->kids.size()) ? &like->kids[i] : nullptr, hob, lean);
      }
      *hob += "] :: " + text(t) + ")"; *lean += " )";
    }
  }
};

} // namespace

TEST(LeanMatch, Written) {
  const char* path = std::getenv("HOBBES_LEAN_MATCH");
  if (path == nullptr || *path == '\0') {
    return;
  }
  std::ofstream out(path);
  EXPECT_TRUE(static_cast<bool>(out));

  // (more matches, or others, for a longer look than difftest.sh takes)
  const char* countText = std::getenv("HOBBES_LEAN_MATCH_COUNT");
  const char* seedText  = std::getenv("HOBBES_LEAN_MATCH_SEED");
  const size_t count = (countText != nullptr && *countText != '\0') ? str::to<size_t>(countText) : 400;

  cc    c;
  Maker m;
  if (seedText != nullptr && *seedText != '\0') {
    m.rnd = str::to<unsigned int>(seedText);
  }
  size_t written = 0, refused = 0;
  for (unsigned int id = 0; written < count && id < 10 * count; ++id) {
    const unsigned int ncols = 1 + m.next() % 3;
    std::vector<Ty> tys;
    for (unsigned int i = 0; i < ncols; ++i) { tys.push_back(m.type(1 + m.next() % 2)); }

    // the rows, and a last one that takes anything
    const unsigned int nrows = 1 + m.next() % 5;
    std::vector<std::vector<P>> rows;
    std::string hobRows, leanRows;
    for (unsigned int r = 0; r <= nrows; ++r) {
      std::vector<P> ps;
      std::string    hob, lean;
      for (unsigned int i = 0; i < ncols; ++i) {
        ps.push_back(r == nrows ? P() : m.pattern(tys[i]));
        hob += " "; lean += " ";
        Maker::write(ps.back(), &hob, &lean);
      }
      std::string guard = "-";
      if (r < nrows && m.next() % 4 == 0) {
        const unsigned int g = m.next() % 3;
        guard = str::from(g);
        hob += " where t." + str::from(ncols + g);
      }
      rows.push_back(ps);
      hobRows  += " |" + hob + " -> " + str::from(r);
      leanRows += "row " + str::from(id) + " " + guard + " " + str::from(r) + lean + "\n";
    }

    // the values to run it on
    std::string hobVals, leanCases;
    std::vector<std::string> cases;
    for (unsigned int k = 0; k < 16; ++k) {
      const std::vector<P>* like = (k % 4 == 3) ? nullptr : &rows[m.next() % rows.size()];
      std::string hob = "(", lean;
      for (unsigned int i = 0; i < ncols; ++i) {
        lean += " ";
        m.value(tys[i], like != nullptr ? &(*like)[i] : nullptr, &hob, &lean);
        hob += ", ";
      }
      const unsigned int guards = m.next() % 8;
      for (unsigned int g = 0; g < 3; ++g) {
        hob += std::string((guards >> g) & 1 ? "true" : "false") + (g < 2 ? ", " : ")");
      }
      hobVals += (k > 0 ? ", " : "") + hob;
      cases.push_back(str::from(guards) + " RESULT" + lean);
    }

    std::string scrutinees;
    for (unsigned int i = 0; i < ncols; ++i) { scrutinees += " t." + str::from(i); }
    const std::string expr = "map(\\t. match" + scrutinees + " with" + hobRows + ", [" + hobVals + "])";

    const array<int>* results = nullptr;
    try {
      results = c.compileFn<const array<int>*()>(expr)();
    } catch (std::exception& ex) {
      // (a match with a row that no value reaches is refused)
      if (std::string(ex.what()).find("nreachable") == std::string::npos) {
        std::cout << expr << "\n" << ex.what() << std::endl;
        EXPECT_TRUE(false);
      }
      ++refused;
      resetMemoryPool();
      continue;
    }
    EXPECT_EQ(results->size, cases.size());
    out << leanRows;
    for (size_t k = 0; k < cases.size(); ++k) {
      std::string line = cases[k];
      line.replace(line.find("RESULT"), 6, str::from(results->data[k]));
      out << "case " << id << " " << line << "\n";
    }
    ++written;
    resetMemoryPool();
  }
  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
  EXPECT_EQ(written, count);
  std::cout << "    (" << refused << " matches with a row no value reaches were left out)" << std::endl;
}
