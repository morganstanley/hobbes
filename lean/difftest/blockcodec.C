/*
 * The group LeanBlockCodec: has the model of the prelude's 'readFrom' and
 * 'writeTo' (lean/HobbesCore/BlockCodec.lean) checked against the compiler's.
 *
 * With HOBBES_LEAN_BLOCKCODEC naming a file, it makes types at random out
 * of (), byte, int, long, variants, tuples and arrays, and values of each.
 * Compiled code writes each value to memory, and reads values of the type
 * back from what was written and from the same bytes cut short, changed or
 * with more after them. It writes
 *
 *   limit BYTES
 *   w TYPE | VALUE | BYTES
 *   r TYPE | BYTES | whole CONSUMED BYTES
 *   r TYPE | BYTES | short
 *   r TYPE | BYTES | refused
 *
 * 'limit' is the most bytes one array may take (maxBlockCodecArrayBytes,
 * made small here so that it is met). A 'w' line has the bytes written for
 * a value. An 'r' line has what a read of some bytes came to: a value (how
 * many bytes were read, and the bytes that value is written as), or the
 * bytes ran out, or they were refused.
 *
 * A type is 'U', 'P' and a size, '( A TYPE )', '( R TYPE... )' or
 * '( V TYPE... )'; a value 'U', 'P' and its bytes, '( A VALUE... )',
 * '( R VALUE... )' or '( C CTOR VALUE )'. Bytes are hex digits, '-' for none.
 *
 * 'difftest --blockcodec' has the model write and read the same.
 */
#include <hobbes/hobbes.H>
#include <hobbes/util/codec.H>
#include "test.H"

#include <csetjmp>
#include <cstdlib>
#include <fstream>
#include <string>
#include <vector>

using namespace hobbes;

namespace {

struct Ty {
  int             kind = 0; // 0: (), 1: byte, 2: int, 3: long, 4: variant, 5: tuple, 6: array
  std::vector<Ty> parts;
};

struct Val {
  unsigned long    n = 0; // the number, or the constructor
  std::vector<Val> kids;
};

std::string hex(const std::string& bs) {
  if (bs.empty()) { return "-"; }
  static const char* ds = "0123456789abcdef";
  std::string r;
  for (char b : bs) {
    r += ds[(static_cast<unsigned char>(b) >> 4) & 0xf];
    r += ds[static_cast<unsigned char>(b) & 0xf];
  }
  return r;
}

size_t primSize(int kind) { return kind == 1 ? 1 : kind == 2 ? 4 : 8; }

struct Maker {
  unsigned int rnd = 13579;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }

  Ty type(unsigned int depth) {
    Ty t;
    const unsigned int k = depth == 0 ? next() % 4 : next() % 10;
    if (k < 4) {
      t.kind = static_cast<int>(k);
    } else if (k < 8) {
      t.kind = k < 6 ? 4 : 5;
      const unsigned int n = 2 + next() % 2;
      for (unsigned int i = 0; i < n; ++i) { t.parts.push_back(type(depth - 1)); }
    } else {
      t.kind = 6;
      t.parts.push_back(type(depth - 1));
    }
    return t;
  }

  static std::string text(const Ty& t) {
    switch (t.kind) {
    case 0: return "()";
    case 1: return "byte";
    case 2: return "int";
    case 3: return "long";
    case 6: return "[" + text(t.parts[0]) + "]";
    default: break;
    }
    const bool  rec = t.kind == 5 && asRecord(t);
    std::string s   = t.kind == 4 ? "|" : rec ? "{" : "(";
    for (size_t i = 0; i < t.parts.size(); ++i) {
      if (i > 0) { s += (t.kind == 4 || rec) ? ", " : " * "; }
      if (t.kind == 4) { s += "c" + str::from(i) + ":"; }
      if (rec) { s += "f" + str::from(i) + ":"; }
      s += text(t.parts[i]);
    }
    return s + (t.kind == 4 ? "|" : rec ? "}" : ")");
  }

  // Members are written as a tuple's, or as a record's where the first is
  // itself in parentheses: a type '((a * b) * c)' is not one the parser
  // reads. The two are sent the same way.
  static bool asRecord(const Ty& t) {
    return t.parts[0].kind == 0 || (t.parts[0].kind == 5 && !asRecord(t.parts[0]));
  }

  static std::string model(const Ty& t) {
    if (t.kind == 0) { return "U"; }
    if (t.kind < 4) { return "P " + str::from(primSize(t.kind)); }
    std::string s = t.kind == 4 ? "( V" : t.kind == 5 ? "( R" : "( A";
    for (const auto& p : t.parts) { s += " " + model(p); }
    return s + " )";
  }

  Val value(const Ty& t) {
    Val v;
    if (t.kind == 0) {
    } else if (t.kind < 4) {
      v.n = next() % 4 == 0 ? next() : next() % 3;
    } else if (t.kind == 4) {
      v.n = next() % t.parts.size();
      v.kids.push_back(value(t.parts[v.n]));
    } else if (t.kind == 5) {
      for (const auto& pt : t.parts) { v.kids.push_back(value(pt)); }
    } else {
      const unsigned int n = next() % 4;
      for (unsigned int i = 0; i < n; ++i) { v.kids.push_back(value(t.parts[0])); }
    }
    return v;
  }

  static void write(const Ty& t, const Val& v, std::string* hob, std::string* lean) {
    if (t.kind == 0) {
      *hob += "()"; *lean += "U";
    } else if (t.kind < 4) {
      const size_t  sz = primSize(t.kind);
      unsigned long n  = t.kind == 1 ? (v.n & 0xff) : v.n;
      std::string   bs;
      for (size_t i = 0; i < sz; ++i) { bs += static_cast<char>((n >> (8 * i)) & 0xff); }
      if (t.kind == 1) {
        *hob += "0X" + hex(bs);
      } else {
        *hob += str::from(n) + (t.kind == 3 ? "L" : "");
      }
      *lean += "P " + hex(bs);
    } else if (t.kind == 4) {
      *hob += "(|c" + str::from(v.n) + "="; *lean += "( C " + str::from(v.n) + " ";
      write(t.parts[v.n], v.kids[0], hob, lean);
      *hob += "| :: " + text(t) + ")"; *lean += " )";
    } else {
      const bool rec = t.kind == 5 && asRecord(t);
      *hob += t.kind == 6 ? "([" : rec ? "{" : "("; *lean += t.kind == 5 ? "( R" : "( A";
      for (size_t i = 0; i < v.kids.size(); ++i) {
        if (i > 0) { *hob += ", "; }
        if (rec) { *hob += "f" + str::from(i) + "="; }
        *lean += " ";
        write(t.kind == 5 ? t.parts[i] : t.parts[0], v.kids[i], hob, lean);
      }
      *hob += t.kind == 6 ? ("] :: " + text(t) + ")") : rec ? "}" : ")"; *lean += " )";
    }
  }
};

// Compiled code run against memory, as test/Codec.C runs it: a read that
// runs out of bytes or is refused leaves by siglongjmp, not by an exception
// through compiled frames.
struct ChannelRun {
  FDMemoryChannel  ch;
  FDMemoryChannel* prev = nullptr;
  sigjmp_buf       left; // jumped to with 1 (out of bytes) or 2 (refused)
};

const int channelFD = 1 << 20;

template <typename F>
#if defined(__GNUC__)
__attribute__((noinline))
#endif
int runOnChannel(ChannelRun& d, const F& f) {
  d.prev = setFDMemoryChannel(&d.ch);
  const int how = sigsetjmp(d.left, 0);
  if (how != 0) {
    setFDMemoryChannel(d.prev);
    return how;
  }
  f();
  setFDMemoryChannel(d.prev);
  return 0;
}

void openChannel(ChannelRun* d, const std::string& in) {
  d->ch.fd        = channelFD;
  d->ch.in        = in.data();
  d->ch.inLen     = in.size();
  d->ch.inPos     = 0;
  d->ch.refill    = [d](FDMemoryChannel*) -> bool { siglongjmp(d->left, 1); };
  d->ch.malformed = [d](FDMemoryChannel*) { siglongjmp(d->left, 2); };
}

using Writer = void (*)(int, long);
using Reader = void (*)(int);

} // namespace

TEST(LeanBlockCodec, Written) {
  const char* path = std::getenv("HOBBES_LEAN_BLOCKCODEC");
  if (path == nullptr || *path == '\0') {
    return;
  }
  std::ofstream out(path);
  EXPECT_TRUE(static_cast<bool>(out));

  const size_t limit    = 64;
  const size_t oldLimit = maxBlockCodecArrayBytes();
  setMaxBlockCodecArrayBytes(limit);
  out << "limit " << limit << "\n";

  cc    c;
  Maker m;
  for (unsigned int id = 0; id < 300; ++id) {
    const Ty          t  = m.type(1 + m.next() % 3);
    const std::string tt = Maker::text(t);
    const std::string mt = Maker::model(t);

    const size_t             count = 6;
    std::string              hobVals;
    std::vector<std::string> leanVals;
    for (size_t k = 0; k < count; ++k) {
      std::string h, l;
      Maker::write(t, m.value(t), &h, &l);
      hobVals += std::string(k > 0 ? ", " : "") + h;
      leanVals.push_back(l);
    }

    Writer writer = nullptr;
    Reader reader = nullptr;
    try {
      writer = c.compileFn<void(int, long)>("fd", "i", "writeTo(fd, ([" + hobVals + "] :: [" + tt + "])[i])");
      reader = c.compileFn<void(int)>("fd", "writeTo(fd, readFrom(fd) :: " + tt + ")");
    } catch (std::exception& ex) {
      std::cout << tt << "\n" << ex.what() << std::endl;
      EXPECT_TRUE(false);
      continue;
    }

    for (size_t k = 0; k < count; ++k) {
      std::string wire;
      {
        ChannelRun* d = new ChannelRun();
        openChannel(d, std::string());
        const long i = static_cast<long>(k);
        EXPECT_EQ(runOnChannel(*d, [writer, i]() { writer(channelFD, i); }), 0);
        wire = d->ch.out;
        delete d;
      }
      out << "w " << mt << " | " << leanVals[k] << " | " << hex(wire) << "\n";

      // what was written; that and more; that cut short; that with a byte changed (twice)
      std::vector<std::string> inputs;
      inputs.push_back(wire);
      {
        std::string more = wire;
        const unsigned int n = 1 + m.next() % 3;
        for (unsigned int j = 0; j < n; ++j) { more += static_cast<char>(m.next() & 0xff); }
        inputs.push_back(more);
      }
      if (!wire.empty()) {
        inputs.push_back(wire.substr(0, m.next() % wire.size()));
        for (unsigned int j = 0; j < 2; ++j) {
          std::string changed = wire;
          const size_t at = m.next() % changed.size();
          changed[at] = static_cast<char>(m.next() % 3 == 0 ? (m.next() & 0xff) : (m.next() % 5));
          inputs.push_back(changed);
        }
      }

      for (const auto& in : inputs) {
        ChannelRun* d = new ChannelRun();
        openChannel(d, in);
        const int how = runOnChannel(*d, [reader]() { reader(channelFD); });
        out << "r " << mt << " | " << hex(in) << " | ";
        if (how == 0) {
          out << "whole " << d->ch.inPos << " " << hex(d->ch.out) << "\n";
        } else {
          out << (how == 1 ? "short" : "refused") << "\n";
        }
        delete d;
      }
    }
    resetMemoryPool();
  }
  setMaxBlockCodecArrayBytes(oldLimit);
  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
}
