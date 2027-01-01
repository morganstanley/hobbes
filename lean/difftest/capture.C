/*
 * The group LeanCapture: has the model of how the groups of a regular
 * expression are found in a text (lean/HobbesCore/Capture.lean) checked
 * against the compiler (makeCaptureTable in lib/hobbes/lang/pat/regex.C,
 * regexCaptureTrace in the prelude, regexCaptureSpans and
 * regexCaptureSpansOf in lib/hobbes/eval/funcdefs.C).
 *
 * With HOBBES_LEAN_CAPTURE naming a file, it makes regular expressions
 * with named groups at random (characters, '.', ranges and their
 * complements, repetition with '*', '+' and '?', alternatives, and groups
 * around any of those, one inside another and under repetition), puts one
 * to three of them in the rows of a match with a default, each row giving
 * what its groups bound, compiles the match, and runs it on texts: some
 * made at random, some made to be matched by one of the rows.
 *
 * Every match is compiled twice. Once as it is, where each expression's
 * table has an automaton of the expression reversed. And once, its groups
 * renamed so that it is made again, with the compiler allowed only as many
 * DFA states as the match itself needs (cc::regexMaxDFAStates), where an
 * expression whose reversed automaton does not fit in what is left gets
 * the table that does without one.
 *
 * The table of each expression is the one the compiled match reads: it is
 * asked for with makeRegexFn on the same expressions, with the compiler
 * allowed no DFA states at all, so that the answer can only be what the
 * compiler kept when it compiled the match. The positions the table gives
 * for a text are found by the expression unpackCaptureVars makes for the
 * match, compiled by itself.
 *
 * It writes a line for each expression of each match,
 *
 *   EXPR ; SLOTS ; TABLE | TEXT=T:SPANS:BOUND TEXT=O:SPANS ...
 *
 * with the expression as it is read ("( S a b )" for one then another,
 * "( A a b )" for either, "( * a )", "( R lo hi )" for a character from lo
 * to hi, "E" for nothing, "( G s a )" for a group whose positions are in
 * slots s and s+1), how many slots it has, its table as ints, and for each
 * text (in hex, "-" for the empty one) the positions found, and, where the
 * compiled match took the expression's row ("T"), what the match bound
 * each group to.
 *
 * 'difftest --capture' has the model read the same tables for the same
 * texts, and compares.
 */
#include <hobbes/hobbes.H>
#include <hobbes/lang/pat/regex.H>
#include "test.H"

#include <cstdlib>
#include <fstream>
#include <memory>
#include <set>
#include <string>
#include <vector>

using namespace hobbes;

namespace {

struct R;
using RP = std::shared_ptr<R>;
struct R {
  enum Kind { Chr, Dot, Range, NotChr, Seq, Alt, Star, Plus, Opt, Group } kind;
  char lo = 'a', hi = 'a';
  RP   a, b;
  unsigned int name  = 0; // Group: which name
  unsigned int quant = 0; // Group: nothing, '*', '+' or '?' after it
};

struct Maker {
  unsigned int rnd = 13579;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }
  char letter() { return static_cast<char>('a' + next() % 3); }

  RP group(const RP& body) {
    auto r = std::make_shared<R>();
    r->kind  = R::Group;
    r->a     = body;
    r->name  = next() % 4;
    r->quant = next() % 3 == 0 ? 1 + next() % 3 : 0;
    return r;
  }

  RP make(unsigned int depth) {
    auto r = std::make_shared<R>();
    const unsigned int k = depth == 0 ? next() % 8 : next() % 24;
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
    } else if (k < 20) {
      r->kind = k < 17 ? R::Star : (k < 19 ? R::Plus : R::Opt);
      r->a = make(depth - 1);
    } else {
      return group(make(depth - 1));
    }
    return r;
  }

  // a field of a fixed width before a delimiter, whose automaton reversed
  // is much larger than its own
  RP field() {
    RP body;
    for (unsigned int n = 2 + next() % 4; n > 0; --n) {
      auto d = std::make_shared<R>();
      d->kind = next() % 3 == 0 ? R::NotChr : R::Dot;
      d->lo = letter();
      if (body) {
        auto s = std::make_shared<R>();
        s->kind = R::Seq;
        s->a = body;
        s->b = d;
        body = s;
      } else {
        body = d;
      }
    }
    auto f = std::make_shared<R>();
    f->kind = R::Group;
    f->a = body;
    f->name = 0;
    auto c = std::make_shared<R>();
    c->kind = R::Chr;
    c->lo = letter();
    auto s = std::make_shared<R>();
    s->kind = R::Seq;
    s->a = f;
    s->b = c;
    auto t = std::make_shared<R>();
    t->kind = R::Seq;
    t->a = s;
    t->b = group(make(1));
    return t;
  }

  static bool hasGroup(const RP& r) {
    return r && (r->kind == R::Group || hasGroup(r->a) || hasGroup(r->b));
  }
  static void names(const RP& r, std::set<unsigned int>* out) {
    if (r) {
      if (r->kind == R::Group) {
        out->insert(r->name);
      }
      names(r->a, out);
      names(r->b, out);
    }
  }

  static bool atom(const RP& r) {
    return r->kind == R::Chr || r->kind == R::Dot || r->kind == R::Range || r->kind == R::NotChr;
  }
  static const char* quantOf(unsigned int q) { return q == 1 ? "*" : (q == 2 ? "+" : (q == 3 ? "?" : "")); }

  // as the expression is written, its groups named 'prefix' and a digit
  static std::string text(const RP& r, char prefix) {
    switch (r->kind) {
    case R::Chr:    return std::string(1, r->lo);
    case R::Dot:    return ".";
    case R::Range:  return std::string("[") + r->lo + "-" + r->hi + "]";
    case R::NotChr: return std::string("[^") + r->lo + "]";
    case R::Seq:    return part(r->a, prefix) + part(r->b, prefix);
    // (the right side of '|' is all that follows it, so an alternative on the
    // left is written in a group to be read as one)
    case R::Alt:    return part(r->a, prefix) + "|" + text(r->b, prefix);
    case R::Star:   return operand(r->a, prefix) + "*";
    case R::Plus:   return operand(r->a, prefix) + "+";
    case R::Opt:    return operand(r->a, prefix) + "?";
    // (what is written after a group is read as part of what the group binds)
    default:        return std::string("(?<") + prefix + str::from(r->name) + ">" + text(r->a, prefix) + ")" + quantOf(r->quant);
    }
  }
  static std::string part(const RP& r, char prefix) { return r->kind == R::Alt ? "(" + text(r, prefix) + ")" : text(r, prefix); }
  static std::string operand(const RP& r, char prefix) { return atom(r) ? text(r, prefix) : "(" + text(r, prefix) + ")"; }

  // as it is read, a group by the slot its name has among 'ns'
  static std::string range(int lo, int hi) { return "( R " + str::from(lo) + " " + str::from(hi) + " )"; }
  static std::string quantified(unsigned int q, const std::string& a) {
    switch (q) {
    case 1:  return "( * " + a + " )";
    case 2:  return "( S " + a + " ( * " + a + " ) )";
    case 3:  return "( A " + a + " E )";
    default: return a;
    }
  }
  static std::string read(const RP& r, const std::set<unsigned int>& ns) {
    switch (r->kind) {
    case R::Chr:    return range(r->lo, r->lo);
    case R::Dot:    return range(0, 255);
    case R::Range:  return range(r->lo, r->hi);
    case R::NotChr: return "( A " + range(0, r->lo - 1) + " " + range(r->lo + 1, 255) + " )";
    case R::Seq:    return "( S " + read(r->a, ns) + " " + read(r->b, ns) + " )";
    case R::Alt:    return "( A " + read(r->a, ns) + " " + read(r->b, ns) + " )";
    case R::Star:   return quantified(1, read(r->a, ns));
    case R::Plus:   return quantified(2, read(r->a, ns));
    case R::Opt:    return quantified(3, read(r->a, ns));
    default: {
      size_t slot = 0;
      for (unsigned int n : ns) {
        if (n == r->name) {
          break;
        }
        slot += 2;
      }
      return "( G " + str::from(slot) + " " + quantified(r->quant, read(r->a, ns)) + " )";
    }}
  }

  char any() {
    static const unsigned char cs[] = { 'a', 'b', 'c', 'd', 0x00, 0x80, 0xff };
    return static_cast<char>(cs[next() % 5 == 0 ? 4 + next() % 3 : next() % 4]);
  }

  // a text the expression matches
  void sample(const RP& r, std::string* s) {
    switch (r->kind) {
    case R::Chr:    s->push_back(r->lo); break;
    case R::Dot:    s->push_back(any()); break;
    case R::Range:  s->push_back(next() % 2 == 0 ? r->lo : r->hi); break;
    case R::NotChr: s->push_back(static_cast<char>(r->lo == 'a' ? 'b' + next() % 3 : 'a')); break;
    case R::Seq:    sample(r->a, s); sample(r->b, s); break;
    case R::Alt:    sample(next() % 2 == 0 ? r->a : r->b, s); break;
    case R::Star:   for (unsigned int n = next() % 3; n > 0; --n) { sample(r->a, s); } break;
    case R::Plus:   for (unsigned int n = 1 + next() % 2; n > 0; --n) { sample(r->a, s); } break;
    case R::Opt:    if (next() % 2 == 0) { sample(r->a, s); } break;
    default:
      switch (r->quant) {
      case 1:  for (unsigned int n = next() % 3; n > 0; --n) { sample(r->a, s); } break;
      case 2:  for (unsigned int n = 1 + next() % 2; n > 0; --n) { sample(r->a, s); } break;
      case 3:  if (next() % 2 == 0) { sample(r->a, s); } break;
      default: sample(r->a, s); break;
      }
      break;
    }
  }
};

std::string hex(const char* d, size_t n) {
  static const char* ds = "0123456789abcdef";
  if (n == 0) {
    return "-";
  }
  std::string r;
  for (size_t i = 0; i < n; ++i) {
    const auto b = static_cast<unsigned char>(d[i]);
    r.push_back(ds[b >> 4]);
    r.push_back(ds[b & 0x0f]);
  }
  return r;
}
std::string hex(const std::string& s) { return hex(s.data(), s.size()); }

using MatchFn = const array<const array<char>*>* (*)(const array<char>*);
using SpansFn = const array<long>* (*)(const array<char>*);

}

TEST(LeanCapture, Written) {
  const char* path = std::getenv("HOBBES_LEAN_CAPTURE");
  if (path == nullptr) {
    return;
  }
  std::ofstream out(path);
  EXPECT_TRUE(static_cast<bool>(out));

  cc c;
  const size_t allowed = c.regexMaxDFAStates();
  const LexicalAnnotation la = LexicalAnnotation::null();

  Maker m;
  size_t written = 0, withDFA = 0, without = 0, runs = 0, taken = 0;
  for (unsigned int i = 0; written < 900 && i < 4000; ++i) {
    const size_t nrows = 1 + m.next() % 3;
    std::vector<RP> rows;
    for (size_t k = 0; k < nrows; ++k) {
      RP r = m.next() % 5 == 0 ? m.field() : m.make(1 + m.next() % 3);
      if (!Maker::hasGroup(r)) {
        r = m.group(r);
      }
      rows.push_back(r);
    }

    std::vector<std::string> texts;
    for (unsigned int k = 0; k < 16; ++k) {
      std::string s;
      if (k % 4 == 0) {
        for (unsigned int n = m.next() % 6; n > 0; --n) { s.push_back(m.any()); }
      } else {
        m.sample(rows[m.next() % rows.size()], &s);
        if (k % 4 == 3 && !s.empty()) {
          // nearly one that matches
          switch (m.next() % 3) {
          case 0:  s[m.next() % s.size()] = m.any(); break;
          case 1:  s.erase(m.next() % s.size(), 1); break;
          default: s.insert(m.next() % (s.size() + 1), 1, m.any()); break;
          }
        }
      }
      if (s.size() > 30) {
        s.resize(30);
      }
      texts.push_back(s);
    }

    // as it is, and then with only the DFA states the match itself needs
    for (int way = 0; way < 2; ++way) {
      const char prefix = way == 0 ? 'g' : 'h';

      std::string hobRows;
      Regexes     rgxs;
      std::vector<std::string>            leanRows;
      std::vector<std::set<unsigned int>> names(nrows);
      for (size_t k = 0; k < nrows; ++k) {
        Maker::names(rows[k], &names[k]);
        const std::string t = Maker::text(rows[k], prefix);
        hobRows += " | '" + t + "' -> [\"" + str::from(k + 1) + "\"";
        for (unsigned int n : names[k]) {
          hobRows += std::string(", ") + prefix + str::from(n);
        }
        hobRows += "]";
        rgxs.push_back(parseRegex(t));
        leanRows.push_back(Maker::read(rows[k], names[k]));
      }
      hobRows += " | _ -> [\"0\"]";
      const std::string expr = "match s with" + hobRows;

      MatchFn f = nullptr;
      bool    refused = false;
      for (size_t states = way == 0 ? allowed : 1; f == nullptr && !refused && states <= allowed; ++states) {
        c.regexMaxDFAStates(states);
        try {
          f = c.compileFn<const array<const array<char>*>*(const array<char>*)>("s", expr);
        } catch (std::exception& ex) {
          const std::string what = ex.what();
          if (what.find("DFA states") != std::string::npos && way == 1) {
            continue;
          }
          // (a match with a row that no text reaches is refused)
          if (what.find("nreachable") == std::string::npos) {
            std::cout << expr << "\n" << what << std::endl;
            EXPECT_TRUE(false);
          }
          refused = true;
        }
      }
      if (f == nullptr) {
        c.regexMaxDFAStates(allowed);
        resetMemoryPool();
        continue;
      }

      // the tables the match reads: with no DFA states allowed, makeRegexFn
      // can only answer with what it kept for these expressions
      c.regexMaxDFAStates(0);
      CRegexes kept;
      bool     had = true;
      try {
        kept = makeRegexFn(&c, rgxs, la);
      } catch (std::exception& ex) {
        std::cout << expr << "\n" << ex.what() << std::endl;
        had = false;
      }
      c.regexMaxDFAStates(allowed);
      EXPECT_TRUE(had);
      if (!had) {
        continue;
      }

      std::vector<std::vector<int>> tables(nrows);
      std::vector<SpansFn>          spansOf(nrows, nullptr);
      for (size_t k = 0; k < nrows; ++k) {
        auto table = kept.captureTableAt.find(k);
        EXPECT_TRUE(table != kept.captureTableAt.end());
        const array<int>* t = c.compileFn<const array<int>*()>(var(table->second.name, la))();
        tables[k].assign(t->data, t->data + t->size);
        EXPECT_EQ(tables[k][CaptureTableSimulated] != 0, table->second.simulated);

        const CVarDefs defs = unpackCaptureVars("s", "s", "spans", kept, k, la);
        EXPECT_EQ(defs.size(), names[k].size() + 1);
        spansOf[k] = c.compileFn<const array<long>*(const array<char>*)>("s", defs[0].second);
      }

      std::vector<std::string> lines(nrows);
      for (const auto& text : texts) {
        const array<char>* s = makeString(text);
        const array<const array<char>*>* bound = f(s);
        EXPECT_TRUE(bound->size >= 1 && bound->data[0]->size == 1);
        const size_t row = static_cast<size_t>(bound->data[0]->data[0] - '0');
        EXPECT_TRUE(row <= nrows);
        if (row > nrows) {
          continue;
        }

        for (size_t k = 0; k < nrows; ++k) {
          const array<long>* sp = spansOf[k](s);
          EXPECT_EQ(sp->size, 2 * names[k].size());

          std::string& l = lines[k];
          l += " " + hex(text) + "=" + (row == k + 1 ? "T" : "O") + ":";
          for (size_t j = 0; j < sp->size; ++j) {
            l += (j > 0 ? "," : "") + str::from(sp->data[j]);
          }
          if (row == k + 1) {
            EXPECT_EQ(bound->size, names[k].size() + 1);
            l += ":";
            for (size_t j = 1; j < bound->size; ++j) {
              l += (j > 1 ? "," : "") + hex(bound->data[j]->data, bound->data[j]->size);
            }
            ++taken;
          }
          ++runs;
        }
      }

      for (size_t k = 0; k < nrows; ++k) {
        out << leanRows[k] << " ; " << 2 * names[k].size() << " ;";
        for (int x : tables[k]) {
          out << " " << x;
        }
        out << " |" << lines[k] << "\n";
        ++written;
        if (tables[k][CaptureTableSimulated] != 0) {
          ++without;
        } else {
          ++withDFA;
        }
      }
      resetMemoryPool();
    }
  }
  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
  std::cout << written << " tables (" << withDFA << " with an automaton, " << without << " without), "
            << runs << " runs, " << taken << " of them rows the match took" << std::endl;
  EXPECT_TRUE(written >= 900);
  EXPECT_TRUE(withDFA >= 300);
  EXPECT_TRUE(without >= 80);
  EXPECT_TRUE(taken > runs / 8);
}
