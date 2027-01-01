/*
 * The group LeanDfaFn: has the model of the function a DFA is compiled to
 * (lean/HobbesCore/DfaFn.lean) checked against the functions
 * makeExprDFAFunc and makeInterpDFAFunc make
 * (lib/hobbes/lang/pat/regex.C), the second of which runs the prelude's
 * runRegexDFA.
 *
 * With HOBBES_LEAN_DFAFN naming a file, it makes DFA tables at random
 * (states with one range of every character, with short ranges, with long
 * ones, with ranges that begin at the first character and end at the last,
 * and with none), has defineRegexDFAFn make each into a function both
 * ways, and runs both on texts made of characters at and either side of
 * the ends of the ranges. It writes a line for each table and way,
 *
 *   E|I ; LO-HI>T LO-HI>T ... @ACC ; ... | TEXT=R TEXT=R ...
 *
 * with the way ("E" as an expression, "I" as a call on the table), each
 * state's ranges with the state each leads to and what the state accepts,
 * and each text in hex ("-" for the empty one) with what the function gave
 * for it from state 0.
 *
 * Then it has the compiler make the table of one to three regular
 * expressions made at random (regexDFATableOf), and does the same with
 * each such table, writing "RE" and "RI" for the way.
 *
 * 'difftest --dfafn' requires every table to have its ranges in order and
 * apart and to lead only to states it has, and has the model's two functions run the same tables on
 * the same texts, and compares.
 */
#include <hobbes/hobbes.H>
#include <hobbes/lang/pat/regex.H>
#include "test.H"

#include <cstdint>
#include <cstdlib>
#include <fstream>
#include <string>
#include <vector>

using namespace hobbes;

namespace {

struct Maker {
  unsigned int rnd = 24680;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }

  RegexDFATable make() {
    const uint32_t n = 1 + next() % 5;
    RegexDFATable d(n);
    for (auto& s : d) {
      s.acc = next() % 3 == 0 ? -1 : static_cast<int>(next() % 4);
      const unsigned int kind = next() % 8;
      if (kind == 0) {
        // (no range: the state leads nowhere)
        continue;
      }
      if (kind == 1) {
        s.transitions.push_back({{0, 255}, next() % n});
        continue;
      }
      // short ranges are made into a switch on the character, longer ones
      // into a test of each range
      const unsigned int width = kind < 5 ? 2 : 9;
      unsigned int at = next() % 3 == 0 ? 0 : 90 + next() % 8;
      for (unsigned int k = 1 + next() % 5; k > 0 && at <= 255; --k) {
        unsigned int e = at + next() % width;
        if (next() % 9 == 0) {
          e = 255;
        }
        if (e > 255) {
          e = 255;
        }
        s.transitions.push_back({{static_cast<uint8_t>(at), static_cast<uint8_t>(e)}, next() % n});
        at = e + 1 + next() % 3;
        if (next() % 11 == 0) {
          at = 250 + next() % 6;
          if (at <= e) {
            break;
          }
        }
      }
    }
    return d;
  }
};

// a regular expression as it is written, over a few characters
std::string regexText(Maker& m, unsigned int depth) {
  const unsigned int k = depth == 0 ? m.next() % 8 : m.next() % 20;
  const auto letter = [&m]() { return std::string(1, static_cast<char>('a' + m.next() % 3)); };
  if (k < 5) {
    return letter();
  } else if (k == 5) {
    return ".";
  } else if (k == 6) {
    return "[" + letter() + "-" + std::string(1, static_cast<char>('c' + m.next() % 3)) + "]";
  } else if (k == 7) {
    return "[^" + letter() + "]";
  } else if (k < 12) {
    return regexText(m, depth - 1) + regexText(m, depth - 1);
  } else if (k < 15) {
    return "(" + regexText(m, depth - 1) + "|" + regexText(m, depth - 1) + ")";
  } else {
    return "(" + regexText(m, depth - 1) + ")" + (k < 17 ? "*" : (k < 19 ? "+" : "?"));
  }
}

// make a table into a function both ways, run both on texts, and write a
// line for each way (after 'mark')
void writeRuns(std::ostream& out, cc& c, const RegexDFATable& d, const std::string& mark, const std::string& name, const std::vector<std::string>& texts, size_t* runs, size_t* accepted, size_t* stuck);

std::string hex(const std::string& s) {
  static const char* digits = "0123456789abcdef";
  if (s.empty()) {
    return "-";
  }
  std::string r;
  for (char ch : s) {
    const auto b = static_cast<unsigned char>(ch);
    r += digits[b >> 4];
    r += digits[b & 15];
  }
  return r;
}

}

TEST(LeanDfaFn, Written) {
  const char* path = std::getenv("HOBBES_LEAN_DFAFN");
  if (path == nullptr) {
    return;
  }
  std::ofstream out(path);
  EXPECT_TRUE(static_cast<bool>(out));

  cc    c;
  Maker m;
  size_t runs = 0, accepted = 0, stuck = 0;
  for (unsigned int i = 0; i < 600; ++i) {
    const RegexDFATable d = m.make();

    // the characters at and either side of the ends of the ranges
    std::vector<unsigned char> ends;
    for (const auto& s : d) {
      for (const auto& t : s.transitions) {
        for (int x : {t.first.first - 1, static_cast<int>(t.first.first), t.first.first + 1, t.first.second - 1, static_cast<int>(t.first.second), t.first.second + 1}) {
          if (x >= 0 && x <= 255) {
            ends.push_back(static_cast<unsigned char>(x));
          }
        }
      }
    }
    ends.push_back(0);
    ends.push_back(255);
    ends.push_back('a');

    std::vector<std::string> texts;
    texts.push_back("");
    for (unsigned int k = 0; k < 23; ++k) {
      std::string t;
      for (unsigned int len = 1 + m.next() % 5; len > 0; --len) {
        t += static_cast<char>(ends[m.next() % ends.size()]);
      }
      texts.push_back(t);
    }

    writeRuns(out, c, d, "", str::from(i), texts, &runs, &accepted, &stuck);
  }
  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
  EXPECT_EQ(runs, size_t(600 * 2 * 24));
  EXPECT_TRUE(accepted > runs / 8);
  EXPECT_TRUE(stuck > runs / 8);
}

namespace {

void writeRuns(std::ostream& out, cc& c, const RegexDFATable& d, const std::string& mark, const std::string& name, const std::vector<std::string>& texts, size_t* runs, size_t* accepted, size_t* stuck) {
  for (int way = 0; way < 2; ++way) {
    const std::string fname = std::string(way == 0 ? "leanDfaE" : "leanDfaI") + mark + name;
    defineRegexDFAFn(&c, fname, d, way == 0, LexicalAnnotation::null());
    auto f = c.compileFn<int(const array<char>*)>("s", fname + "(s, 0L, size(s), 0)");

    out << mark << (way == 0 ? "E" : "I");
    for (const auto& s : d) {
      out << " ;";
      for (const auto& t : s.transitions) {
        out << " " << static_cast<unsigned int>(t.first.first) << "-" << static_cast<unsigned int>(t.first.second) << ">" << t.second;
      }
      out << " @" << s.acc;
    }
    out << " |";
    for (const auto& t : texts) {
      const int r = f(makeString(t));
      out << " " << hex(t) << "=" << r;
      ++*runs;
      if (r >= 0) {
        ++*accepted;
      }
      if (r < 0 && !t.empty()) {
        ++*stuck;
      }
    }
    out << "\n";
    resetMemoryPool();
  }
}

}

// the tables the compiler makes of regular expressions, made into functions
// the same two ways (which refuses a table whose ranges are not in order and
// apart or that leads out of itself) and run
TEST(LeanDfaFn, CompilerTablesWritten) {
  // (in a file of its own, which difftest.sh puts after the other)
  const char* path = std::getenv("HOBBES_LEAN_DFAFN");
  if (path == nullptr) {
    return;
  }
  const std::string tables = std::string(path) + ".compiler";
  std::ofstream out(tables);
  EXPECT_TRUE(static_cast<bool>(out));

  cc    c;
  Maker m;
  m.rnd = 11223;
  size_t runs = 0, accepted = 0, stuck = 0, states = 0;
  for (unsigned int i = 0; i < 400; ++i) {
    Regexes rs;
    for (unsigned int k = 1 + m.next() % 3; k > 0; --k) {
      rs.push_back(parseRegex(regexText(m, 3)));
    }
    const RegexDFATable d = regexDFATableOf(&c, rs);
    states += d.size();

    std::vector<std::string> texts;
    texts.push_back("");
    for (unsigned int k = 0; k < 23; ++k) {
      std::string t;
      for (unsigned int len = 1 + m.next() % 6; len > 0; --len) {
        t += m.next() % 16 == 0 ? static_cast<char>(m.next() % 256) : static_cast<char>('a' + m.next() % 5);
      }
      texts.push_back(t);
    }
    writeRuns(out, c, d, "R", str::from(i), texts, &runs, &accepted, &stuck);
  }
  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
  EXPECT_EQ(runs, size_t(400 * 2 * 24));
  EXPECT_TRUE(accepted > runs / 8);
  EXPECT_TRUE(stuck > runs / 8);
  EXPECT_TRUE(states > 1200);
}

TEST(LeanDfaFn, ATableThatLeadsOutOfItselfIsRefused) {
  cc c;
  RegexDFATable d(1);
  d[0].transitions.push_back({{'a', 'b'}, 1});
  bool refused = false;
  try {
    defineRegexDFAFn(&c, "leanDfaOut", d, false, LexicalAnnotation::null());
  } catch (std::exception&) {
    refused = true;
  }
  EXPECT_TRUE(refused);

  RegexDFATable o(1);
  o[0].transitions.push_back({{'c', 'd'}, 0});
  o[0].transitions.push_back({{'d', 'e'}, 0});
  refused = false;
  try {
    defineRegexDFAFn(&c, "leanDfaOverlap", o, false, LexicalAnnotation::null());
  } catch (std::exception&) {
    refused = true;
  }
  EXPECT_TRUE(refused);
}
