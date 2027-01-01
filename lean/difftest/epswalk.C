/*
 * The group LeanEpsWalk: has the model's walk for the closure over eps
 * edges (lean/HobbesCore/EpsWalk.lean) checked against findEpsClosure
 * (lib/hobbes/lang/pat/regex.C), which the subset construction for regular
 * expressions takes its sets of states from.
 *
 * With HOBBES_LEAN_EPSWALK naming a file, it makes graphs of eps edges at
 * random (sparse ones and dense ones, chains closed into cycles, cycles
 * joined to cycles, states joined to themselves and states with no edge),
 * has epsClosureOf find the closure of each state, and writes a line for
 * each graph,
 *
 *   N | S>T S>T ... | Q,Q,Q Q,Q ...
 *
 * with the number of states, the edges in order, and for each state in
 * turn the states of its closure in order.
 *
 * 'difftest --epswalk' has the model walk the same graphs, and compares.
 */
#include <hobbes/hobbes.H>
#include <hobbes/lang/pat/regex.H>
#include "test.H"

#include <cstdint>
#include <cstdlib>
#include <fstream>
#include <set>
#include <string>
#include <vector>

namespace {

using Graph = std::vector<std::set<uint32_t>>;

struct Maker {
  unsigned int rnd = 13579;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }

  Graph make(unsigned int kind) {
    const uint32_t n = 1 + next() % (kind == 3 ? 40 : 12);
    Graph g(n);
    switch (kind) {
    case 0: {
      // few edges: mostly trees and short cycles
      for (unsigned int k = next() % (n + 1); k > 0; --k) {
        g[next() % n].insert(next() % n);
      }
      break;
    }
    case 1: {
      // many edges: large components
      for (unsigned int k = next() % (3 * n + 1); k > 0; --k) {
        g[next() % n].insert(next() % n);
      }
      break;
    }
    case 2: {
      // edges forward, as a regex without loops makes, and a few back
      for (uint32_t s = 0; s + 1 < n; ++s) {
        if (next() % 4 != 0) {
          g[s].insert(s + 1 + next() % (n - s - 1));
        }
        if (next() % 3 == 0) {
          g[s].insert(s + 1 + next() % (n - s - 1));
        }
      }
      for (unsigned int k = next() % 3; k > 0; --k) {
        const uint32_t s = next() % n;
        g[s].insert(next() % (s + 1));
      }
      break;
    }
    default: {
      // a chain cut into cycles, each joined to the next or not
      uint32_t at = 0;
      while (at < n) {
        uint32_t len = 1 + next() % 6;
        if (at + len > n) {
          len = n - at;
        }
        for (uint32_t i = 0; i + 1 < len; ++i) {
          g[at + i].insert(at + i + 1);
        }
        if (next() % 4 != 0) {
          g[at + len - 1].insert(at);
        }
        if (at + len < n && next() % 3 != 0) {
          g[at + next() % len].insert(at + len + next() % (n - at - len));
        }
        if (at > 0 && next() % 5 == 0) {
          g[at + next() % len].insert(next() % at);
        }
        at += len;
      }
      break;
    }
    }
    return g;
  }
};

}

TEST(LeanEpsWalk, Written) {
  const char* path = std::getenv("HOBBES_LEAN_EPSWALK");
  if (path == nullptr) {
    return;
  }
  std::ofstream out(path);
  EXPECT_TRUE(static_cast<bool>(out));

  Maker m;
  size_t held = 0, shared = 0;
  for (unsigned int i = 0; i < 4000; ++i) {
    const Graph g = m.make(i % 4);
    const Graph c = hobbes::epsClosureOf(g);
    EXPECT_EQ(c.size(), g.size());

    out << g.size() << " |";
    for (uint32_t s = 0; s < g.size(); ++s) {
      for (uint32_t t : g[s]) {
        out << " " << s << ">" << t;
      }
    }
    out << " |";
    for (uint32_t s = 0; s < c.size(); ++s) {
      out << " ";
      bool first = true;
      for (uint32_t q : c[s]) {
        out << (first ? "" : ",") << q;
        first = false;
      }
      held += c[s].size();
      // (a state other than s that reaches s: they are in one component)
      for (uint32_t q : c[s]) {
        if (q != s && c[q].count(s) != 0) {
          ++shared;
          break;
        }
      }
    }
    out << "\n";
  }
  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
  EXPECT_TRUE(held > 50000);
  EXPECT_TRUE(shared > 10000);
}

TEST(LeanEpsWalk, AnEdgeOutOfTheGraphIsRefused) {
  Graph g(2);
  g[0].insert(1);
  g[1].insert(2);
  bool refused = false;
  try {
    hobbes::epsClosureOf(g);
  } catch (std::exception&) {
    refused = true;
  }
  EXPECT_TRUE(refused);
}
