/*
 * The group LeanStrLit: has the model's reading and writing of a string
 * literal (lean/HobbesCore/StringLiteral.lean) checked against str::unescape
 * and str::trimq (util/str.C, util/str.H) and against hobbesStringLiteral
 * (eval/funcdefs.C), which is reached as the compiler binds it.
 *
 * With HOBBES_LEAN_STRLIT naming a file, it writes there, for each of a set
 * of strings, what each of the three made of it:
 *
 *   u HEX HEX      str::unescape
 *   q HEX HEX      str::trimq
 *   l HEX HEX      hobbesStringLiteral
 *
 * (a string of no bytes is written '-'). The strings are every byte alone,
 * every byte after a backslash, hex escapes of every first and every second
 * digit, whole and cut short, strings that end in a backslash or part of the
 * way through an escape, and strings made at random of the characters the
 * three functions look for and of any byte.
 *
 * 'difftest --strlit' has the model's unescape, trimq and escape make
 * something of each string, and compares the bytes.
 */
#include <hobbes/hobbes.H>
#include <hobbes/util/str.H>
#include "test.H"

#include <cstdlib>
#include <fstream>
#include <string>

using namespace hobbes;

namespace {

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

using LitFn = const array<char>* (*)(const array<char>*);

struct Writer {
  std::ofstream out;
  LitFn         lit = nullptr;
  size_t        count = 0;
  unsigned int  rnd = 2468;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }

  void string(const std::string& s) {
    this->out << "u " << hex(s) << " " << hex(str::unescape(s)) << "\n";
    this->out << "q " << hex(s) << " " << hex(str::trimq(s)) << "\n";
    const array<char>* l = this->lit(makeString(s));
    this->out << "l " << hex(s) << " " << hex(std::string(l->data, l->size)) << "\n";
    if (++this->count % 256 == 0) {
      resetMemoryPool();
    }
  }
};

} // namespace

TEST(LeanStrLit, Written) {
  const char* path = std::getenv("HOBBES_LEAN_STRLIT");
  if (path == nullptr || *path == '\0') {
    return;
  }
  Writer w;
  w.out.open(path);
  EXPECT_TRUE(static_cast<bool>(w.out));

  cc c;
  w.lit = c.compileFn<const array<char>*(const array<char>*)>("s", "hobbesStringLiteral(s)");

  w.string("");
  for (int b = 0; b < 256; ++b) {
    const char ch = static_cast<char>(b);
    w.string(std::string(1, ch));
    w.string(std::string("\\") + ch);
    w.string(std::string("a\\") + ch + "b");
    w.string(std::string("\"") + ch + "\"");
    // hex escapes: every first digit and every second, whole and cut short
    w.string(std::string("\\x") + ch);
    w.string(std::string("\\x") + ch + "4");
    w.string(std::string("\\x4") + ch);
    w.string(std::string("\\x") + ch + ch + ch);
    w.string(std::string("z\\x") + ch + static_cast<char>(w.next()) + "\\");
  }
  for (const char* s : { "\\", "\\\\", "\\\\\\", "a\\", "\\x", "a\\x", "\\x4", "\\\\x41", "\\0", "\\07", "\\00\\",
                         "\"", "\"\"", "\"\"\"", "\"a", "a\"", "\"\\\"", "\\\"", "\\n\\t\\r\\0\\x", "\\x\\x\\x" }) {
    w.string(s);
  }

  static const char alphabet[] = "\\\\\\\\xxnntr00\"\"'4aAfFgG9 \n\t\r";
  for (unsigned int i = 0; i < 8000; ++i) {
    std::string s;
    const unsigned int n = w.next() % 20;
    for (unsigned int k = 0; k < n; ++k) {
      s.push_back(w.next() % 4 == 0 ? static_cast<char>(w.next()) : alphabet[w.next() % (sizeof(alphabet) - 1)]);
    }
    w.string(s);
  }

  w.out.flush();
  EXPECT_TRUE(static_cast<bool>(w.out));
}
