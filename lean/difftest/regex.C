/*
 * The group LeanRegex: has what a regular expression means
 * (lean/HobbesCore/Regex.lean) checked against the automaton the compiler
 * makes of a column of them (lib/hobbes/lang/pat/regex.C).
 *
 * With HOBBES_LEAN_REGEX naming a file, it makes regular expressions at
 * random (characters, '.', ranges and their complements, repetition with
 * '*', '+' and '?', alternatives and groups, and now and then two loops
 * written with a ')' too many, "(x))*(y))*", which is read as a loop whose
 * body begins with a loop), puts one to three of them in
 * the rows of a match with a default, compiles it, and runs it on texts:
 * some made at random, some made to be matched by one of the rows. It
 * writes a line for each match,
 *
 *   EXPR ; EXPR ; EXPR | TEXT=ROW TEXT=ROW ...
 *
 * with each expression as it is read ("( S a b )" for one then another,
 * "( A a b )" for either, "( * a )", "( R lo hi )" for a character from lo
 * to hi, "E" for nothing), each text in hex ("-" for the empty one), and
 * the row the compiled match took (0 for the default).
 *
 * 'difftest --regex' has the model say which row is the first whose
 * expression matches each text, and compares.
 */
#include <hobbes/hobbes.H>
#include "test.H"

#include <cstdlib>
#include <fstream>
#include <memory>
#include <string>
#include <vector>

using namespace hobbes;

namespace {

struct R;
using RP = std::shared_ptr<R>;
struct R {
  enum Kind { Chr, Dot, Range, NotChr, Seq, Alt, Star, Plus, Opt, Loops } kind;
  char lo = 'a', hi = 'a';
  RP   a, b;
};

struct Maker {
  unsigned int rnd = 86420;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }
  char letter() { return static_cast<char>('a' + next() % 3); }

  RP make(unsigned int depth) {
    auto r = std::make_shared<R>();
    const unsigned int k = depth == 0 ? next() % 8 : next() % 20;
    if (k < 5) {
      r->kind = R::Chr;
      r->lo = letter();
    } else if (k == 5) {
      r->kind = R::Dot;
    } else if (k == 6) {
      r->kind = R::Range;
      r->lo = letter();
      r->hi = static_cast<char>(r->lo + next() % 2);
    } else if (k == 7) {
      r->kind = R::NotChr;
      r->lo = letter();
    } else if (k < 12) {
      r->kind = R::Seq;
      r->a = make(depth - 1);
      r->b = make(depth - 1);
    } else if (k < 15) {
      r->kind = R::Alt;
      r->a = make(depth - 1);
      r->b = make(depth - 1);
    } else {
      r->kind = k < 17 ? R::Star : (k < 19 ? R::Plus : R::Opt);
      r->a = make(depth - 1);
    }
    return r;
  }

  static bool atom(const RP& r) {
    return r->kind == R::Chr || r->kind == R::Dot || r->kind == R::Range || r->kind == R::NotChr;
  }

  // as the expression is written
  static std::string text(const RP& r) {
    switch (r->kind) {
    case R::Chr:    return std::string(1, r->lo);
    case R::Dot:    return ".";
    case R::Range:  return std::string("[") + r->lo + "-" + r->hi + "]";
    case R::NotChr: return std::string("[^") + r->lo + "]";
    case R::Seq:    return part(r->a) + part(r->b);
    case R::Alt:    return text(r->a) + "|" + text(r->b);
    case R::Star:   return operand(r->a) + "*";
    case R::Plus:   return operand(r->a) + "+";
    // a ')' with no '(' before it closes a group around all that was read
    case R::Loops:  return "(" + text(r->a) + "))*(" + text(r->b) + "))*";
    default:        return operand(r->a) + "?";
    }
  }
  static std::string part(const RP& r) { return r->kind == R::Alt ? "(" + text(r) + ")" : text(r); }
  static std::string operand(const RP& r) { return atom(r) ? text(r) : "(" + text(r) + ")"; }

  // as it is read
  static std::string range(int lo, int hi) { return "( R " + str::from(lo) + " " + str::from(hi) + " )"; }
  static std::string read(const RP& r) {
    switch (r->kind) {
    case R::Chr:    return range(r->lo, r->lo);
    case R::Dot:    return range(0, 255);
    case R::Range:  return range(r->lo, r->hi);
    case R::NotChr: return "( A " + range(0, r->lo - 1) + " " + range(r->lo + 1, 255) + " )";
    case R::Seq:    return "( S " + read(r->a) + " " + read(r->b) + " )";
    case R::Alt:    return "( A " + read(r->a) + " " + read(r->b) + " )";
    case R::Star:   return "( * " + read(r->a) + " )";
    case R::Plus:   return "( S " + read(r->a) + " ( * " + read(r->a) + " ) )";
    case R::Loops:  return "( * ( S ( * " + read(r->a) + " ) " + read(r->b) + " ) )";
    default:        return "( A " + read(r->a) + " E )";
    }
  }

  // a text the expression matches
  void sample(const RP& r, std::string* s) {
    switch (r->kind) {
    case R::Chr:    s->push_back(r->lo); break;
    case R::Dot:    s->push_back(static_cast<char>('a' + next() % 4)); break;
    case R::Range:  s->push_back(next() % 2 == 0 ? r->lo : r->hi); break;
    case R::NotChr: s->push_back(static_cast<char>(r->lo == 'a' ? 'b' + next() % 3 : 'a')); break;
    case R::Seq:    sample(r->a, s); sample(r->b, s); break;
    case R::Alt:    sample(next() % 2 == 0 ? r->a : r->b, s); break;
    case R::Star:   for (unsigned int n = next() % 3; n > 0; --n) { sample(r->a, s); } break;
    case R::Plus:   for (unsigned int n = 1 + next() % 2; n > 0; --n) { sample(r->a, s); } break;
    case R::Loops:
      for (unsigned int n = next() % 3; n > 0; --n) {
        for (unsigned int k = next() % 3; k > 0; --k) { sample(r->a, s); }
        sample(r->b, s);
      }
      break;
    default:        if (next() % 2 == 0) { sample(r->a, s); } break;
    }
  }
};

std::string hex(const std::string& s) {
  static const char* ds = "0123456789abcdef";
  if (s.empty()) {
    return "-";
  }
  std::string r;
  for (char c : s) {
    const auto b = static_cast<unsigned char>(c);
    r.push_back(ds[b >> 4]);
    r.push_back(ds[b & 0x0f]);
  }
  return r;
}

}

TEST(LeanRegex, Written) {
  const char* path = std::getenv("HOBBES_LEAN_REGEX");
  if (path == nullptr) {
    return;
  }
  std::ofstream out(path);
  EXPECT_TRUE(static_cast<bool>(out));

  cc c;
  Maker m;
  size_t written = 0, runs = 0, taken = 0;
  for (unsigned int i = 0; written < 500 && i < 5000; ++i) {
    const size_t nrows = 1 + m.next() % 3;
    std::vector<RP> rows;
    std::string hobRows, leanRows;
    for (size_t k = 0; k < nrows; ++k) {
      rows.push_back(m.make(1 + m.next() % 3));
      if (m.next() % 8 == 0) {
        // a loop whose body begins with a loop, which only an expression
        // written with a ')' too many is read as
        auto l = std::make_shared<R>();
        l->kind = R::Loops;
        l->a = rows.back();
        l->b = m.make(1);
        rows.back() = l;
      }
      std::string t = Maker::text(rows.back());
      if (t.size() < 2) {
        t = "(" + t + ")"; // one character in quotes is a char, not an expression
      }
      hobRows += " | '" + t + "' -> " + str::from(k + 1);
      leanRows += (k > 0 ? " ; " : "") + Maker::read(rows.back());
    }
    hobRows += " | _ -> 0";

    std::vector<std::string> texts;
    for (unsigned int k = 0; k < 24; ++k) {
      std::string s;
      if (k % 3 == 0) {
        for (unsigned int n = m.next() % 6; n > 0; --n) { s.push_back(static_cast<char>('a' + m.next() % 4)); }
      } else {
        m.sample(rows[m.next() % rows.size()], &s);
        if (k % 3 == 2 && !s.empty()) {
          // nearly one that matches
          switch (m.next() % 3) {
          case 0:  s[m.next() % s.size()] = static_cast<char>('a' + m.next() % 4); break;
          case 1:  s.erase(m.next() % s.size(), 1); break;
          default: s.insert(m.next() % (s.size() + 1), 1, static_cast<char>('a' + m.next() % 4)); break;
          }
        }
      }
      if (s.size() > 40) {
        s.resize(40);
      }
      texts.push_back(s);
    }
    std::string hobVals;
    for (size_t k = 0; k < texts.size(); ++k) {
      hobVals += (k > 0 ? ", \"" : "\"") + texts[k] + "\"";
    }
    const std::string expr = "map(\\s. match s with" + hobRows + ", [" + hobVals + "])";

    const array<int>* results = nullptr;
    try {
      results = c.compileFn<const array<int>*()>(expr)();
    } catch (std::exception& ex) {
      // (a match with a row that no text reaches is refused)
      if (std::string(ex.what()).find("nreachable") == std::string::npos) {
        std::cout << expr << "\n" << ex.what() << std::endl;
        EXPECT_TRUE(false);
      }
      resetMemoryPool();
      continue;
    }
    EXPECT_EQ(results->size, texts.size());
    out << leanRows << " |";
    for (size_t k = 0; k < texts.size(); ++k) {
      out << " " << hex(texts[k]) << "=" << results->data[k];
      ++runs;
      if (results->data[k] != 0) {
        ++taken;
      }
    }
    out << "\n";
    ++written;
    resetMemoryPool();
  }
  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
  EXPECT_EQ(written, size_t(500));
  EXPECT_TRUE(taken > runs / 4);
  EXPECT_TRUE(runs - taken > runs / 8);
}
