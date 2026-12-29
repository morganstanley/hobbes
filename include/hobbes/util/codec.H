
#ifndef HOBBES_UTIL_CODEC_HPP_INCLUDED
#define HOBBES_UTIL_CODEC_HPP_INCLUDED

#include <cstring>
#include <iostream>
#include <limits>
#include <map>
#include <stdexcept>
#include <algorithm>
#include <functional>
#include <string>
#include <unistd.h>
#include <vector>

namespace hobbes {

using int128_t = __int128;

#define PRIM_CODEC(T) \
  inline void encode(T x, std::ostream& out) { out.write(reinterpret_cast<const char*>(&x), sizeof(x)); } \
  inline void decode(T* x, std::istream& in) { \
    T value{}; \
    in.read(reinterpret_cast<char*>(&value), sizeof(value)); \
    if (in.gcount() != static_cast<std::streamsize>(sizeof(value))) { \
      throw std::runtime_error("Truncated input decoding a primitive value"); \
    } \
    *x = value; \
  }

PRIM_CODEC(unsigned char);
PRIM_CODEC(char);
PRIM_CODEC(short);
PRIM_CODEC(int);
PRIM_CODEC(long);
PRIM_CODEC(int128_t);
PRIM_CODEC(size_t);
PRIM_CODEC(float);
PRIM_CODEC(double);

// bool is decoded explicitly rather than through PRIM_CODEC: these decoders
// run on data that can be malformed or hostile (the RPC layer decodes type
// and expression descriptions supplied by a peer), and loading any byte other
// than 0 or 1 into a bool is undefined behavior.
inline void encode(bool x, std::ostream& out) {
  const auto b = static_cast<unsigned char>(x ? 1 : 0);
  out.write(reinterpret_cast<const char*>(&b), sizeof(b));
}

inline void decode(bool* x, std::istream& in) {
  unsigned char b = 0;
  in.read(reinterpret_cast<char*>(&b), sizeof(b));
  if (in.gcount() != static_cast<std::streamsize>(sizeof(b))) {
    // a short read must not silently decode as false: this flag decides
    // whether more fields follow, so it changes how the rest is interpreted
    throw std::runtime_error("Truncated input decoding a boolean value");
  }
  if (b > 1) {
    throw std::runtime_error(
      "Invalid boolean value in encoded data: " + std::to_string(static_cast<unsigned int>(b)));
  }
  *x = (b != 0);
}

[[noreturn]] inline void throwTruncated(size_t need, size_t have) {
  throw std::runtime_error(
    "Encoded data is truncated (need " + std::to_string(need) + " bytes but only " +
    std::to_string(have) + " available)");
}

// A length field read out of untrusted data must be checked against what the
// input can actually supply; otherwise a corrupt or hostile count drives an
// unbounded allocation long before the read that would fail.
//
// Two ways to learn what the input can supply, because the streams that carry
// untrusted data do not all support the same one:
//
//  - seeking to the end and back, for file and string streams;
//  - the buffered count, for memory-backed streams that cannot seek.
//
// The second case is not a rare fallback: hobbes::stream::raw_istream sets its
// get area with setg() and does not override seekoff, so tellg() on it always
// fails. That is the stream the RPC path decodes expressions over
// (lang/expr.C decode(const bytes&, ExprPtr*)), so a check that gave up when
// tellg() failed would be inert on exactly the untrusted surface it is meant
// to guard.
inline void ensureAvail(std::istream& in, size_t n, size_t esz) {
  if (n == 0) {
    return;
  }
  if (esz != 0 && n > (std::numeric_limits<size_t>::max() / esz)) {
    throw std::runtime_error("Encoded data length overflows: " + std::to_string(n));
  }
  const size_t need = n * esz;

  const std::streampos cur = in.tellg();
  if (cur >= 0) {
    in.seekg(0, std::ios::end);
    const std::streampos end = in.tellg();
    in.seekg(cur, std::ios::beg);
    if (end < cur || static_cast<size_t>(end - cur) < need) {
      throwTruncated(need, end < cur ? 0 : static_cast<size_t>(end - cur));
    }
    return;
  }

  // Otherwise fall back to what the buffer currently holds. in_avail() is a
  // lower bound in general -- it reports what can be read without blocking,
  // which for some streambufs is less than the input still to come -- so this
  // is deliberately a conservative test rather than a statement about the
  // stream as a whole. Erring in that direction is the safe one: a streambuf
  // that under-reports makes this reject a length it could have satisfied,
  // never accept one it cannot. in_avail() does not over-report, so a hostile
  // count cannot pass here.
  //
  // For raw_istream, the case this exists for, the get area is the entire
  // input and is fixed at construction, so the bound is exact.
  std::streambuf* buf = in.rdbuf();
  if (buf != nullptr) {
    const std::streamsize avail = buf->in_avail();
    if (avail >= 0 && static_cast<size_t>(avail) < need) {
      throwTruncated(need, static_cast<size_t>(avail));
    }
  }
}

// A type or expression description nests as deeply as its bytes say it does,
// and decoding recurses once per level -- as does everything that walks the
// result afterwards, including its own destructor. That data is untrusted (see
// SECURITY.md: it is read from files and handed over by network peers), so
// nesting is bounded here, in a guard the decoders take at each level, rather
// than by running the stack out on a description that is merely deep.
//
// The bound is above the nesting the compiler itself will build, so anything
// hobbes can produce still round-trips through the codec -- except a type that
// quotes expressions inside each other past maxDecodeQuoteNesting, below.
static const unsigned int maxDecodeNesting = 2000;

inline thread_local unsigned int decodeNestingDepth = 0;

class decodeNesting {
public:
  decodeNesting() {
    if (decodeNestingDepth >= maxDecodeNesting) {
      throw std::runtime_error(
        "Encoded data nests more than " + std::to_string(maxDecodeNesting) + " levels deep"
      );
    }
    ++decodeNestingDepth;
  }
  // (not below zero: abandonThreadWork, in lang/threadwork.H, may have put the
  // depth back since)
  ~decodeNesting() { if (decodeNestingDepth > 0) { --decodeNestingDepth; } }

  decodeNesting(const decodeNesting&) = delete;
  decodeNesting& operator=(const decodeNesting&) = delete;
};

// A type can hold an encoded expression (a quoted expression, TExpr) and an
// expression can hold encoded types (the type of an assumption, or the type
// annotated on any node), so the two kinds of description nest in each other.
// A level of that costs much more than a level of the ordinary kind: each is a
// length-prefixed buffer that is copied out of the one around it and held
// while it is decoded, and the type it makes is interned by the structure of
// its expression (TExpr::make), which copies and walks everything inside a
// level once more at that level. Under the bound above alone, a description
// that alternates the two a thousand deep costs a thousand times what the
// same bytes cost at one level. So how deeply quoted expressions nest in each
// other has a bound of its own, taken where a quoted expression is decoded,
// and a much lower one: a quote inside a quote is already unusual. Source can
// nest quotes deeper than this, and a type that does is refused here though
// hobbes produced it.
static const unsigned int maxDecodeQuoteNesting = 4;

inline thread_local unsigned int decodeQuoteNestingDepth = 0;

class decodeQuoteNesting {
public:
  decodeQuoteNesting() {
    if (decodeQuoteNestingDepth >= maxDecodeQuoteNesting) {
      throw std::runtime_error(
        "Encoded data nests quoted expressions more than " + std::to_string(maxDecodeQuoteNesting) + " levels deep"
      );
    }
    ++decodeQuoteNestingDepth;
  }
  ~decodeQuoteNesting() { if (decodeQuoteNestingDepth > 0) { --decodeQuoteNestingDepth; } }

  decodeQuoteNesting(const decodeQuoteNesting&) = delete;
  decodeQuoteNesting& operator=(const decodeQuoteNesting&) = delete;
};

inline void encode(const std::string& x, std::ostream& out) {
  encode(static_cast<size_t>(x.size()), out);
  out.write(x.c_str(), x.size());
}

inline void decode(std::string* x, std::istream& in) {
  size_t n = 0;
  decode(&n, in);

  ensureAvail(in, n, sizeof(char));
  x->resize(n);
  in.read(&((*x)[0]), n);
}

template <typename T>
  inline void encode(const std::vector<T>& xs, std::ostream& out) {
    encode(static_cast<size_t>(xs.size()), out);
    for (const auto& x : xs) {
      encode(x, out);
    }
  }

template <typename T>
  inline void decode(std::vector<T>* xs, std::istream& in) {
    size_t sz = 0;
    decode(&sz, in);

    // every element consumes at least a byte, so a count larger than the
    // remaining input cannot be satisfied however the elements are encoded
    ensureAvail(in, sz, 1);
    for (size_t i = 0; i < sz; ++i) {
      T x;
      decode(&x, in);
      xs->push_back(x);
    }
  }

template <typename U, typename V>
  inline void encode(const std::pair<U, V>& p, std::ostream& out) {
    encode(p.first,  out);
    encode(p.second, out);
  }

template <typename U, typename V>
  inline void decode(std::pair<U, V>* p, std::istream& in) {
    decode(&p->first,  in);
    decode(&p->second, in);
  }

template <typename K, typename V>
  inline void encode(const std::map<K, V>& m, std::ostream& out) {
    encode(m.size(), out);
    for (const auto& p : m) {
      encode(p, out);
    }
  }

template <typename K, typename V>
  inline void decode(std::map<K, V>* m, std::istream& in) {
    size_t sz = 0;
    decode(&sz, in);

    // A map entry consumes at least one byte.  Refuse an impossible count
    // before entering the loop, just as the vector decoder does.
    ensureAvail(in, sz, 1);
    for (size_t i = 0; i < sz; ++i) {
      std::pair<K, V> p;
      decode(&p, in);

      (*m)[p.first] = p.second;
    }
  }

// shorthand for fd I/O
inline void fdread(int fd, char* x, size_t len) {
  if (len == 0) return;

  size_t i = 0;
  do {
    ssize_t di = read(fd, x + i, len - i);

    if (di < 0) {
      if (errno != EINTR) {
        throw std::runtime_error("Couldn't read pipe: " + std::string(strerror(errno)));
      }
    } else if (di == 0) {
      throw std::runtime_error("Process read error (closed pipe)");
    } else {
      i += di;
    }
  } while (i < len);
}

inline void fdread(int fd, unsigned char* x, size_t len) {
  fdread(fd, reinterpret_cast<char*>(x), len);
}

inline void fdread(int fd, char* x) {
  fdread(fd, x, sizeof(char));
}

inline void fdread(int fd, uint8_t* x) {
  fdread(fd, x, sizeof(uint8_t));
}

inline void fdread(int fd, int* x) {
  fdread(fd, reinterpret_cast<char*>(x), sizeof(int));
}

inline void fdread(int fd, uint32_t* x) {
  fdread(fd, reinterpret_cast<char*>(x), sizeof(uint32_t));
}

inline void fdread(int fd, size_t* x) {
  fdread(fd, reinterpret_cast<char*>(x), sizeof(size_t));
}

// the length arrives before the data behind it, so a peer can claim a size it
// will never send, and sizing the target from that claim alone let a couple
// of dozen bytes on the wire name any amount of memory (a claimed 1GiB took a
// net REPL from 65MB to 1.06GB of RSS before a byte of it arrived). Grow as
// the data actually arrives instead, so a length the peer cannot back fails
// on the read that runs out -- the same reasoning as hog's batch reads.
//
// The number of bytes read is unchanged, and so is the wire format.
template <typename C>
  inline void fdreadSized(int fd, C* xs) {
    size_t n = 0;
    fdread(fd, &n);

    xs->clear();
    for (size_t k = 0; k < n; ) {
      size_t j = std::min<size_t>(n - k, 64 * 1024);
      xs->resize(k + j);
      fdread(fd, reinterpret_cast<char*>(&((*xs)[0])) + k, j);
      k += j;
    }
  }

inline void fdread(int fd, std::string* x) {
  fdreadSized(fd, x);
}

template <typename T>
inline void fdread(int fd, std::vector<T>* xs) {
  fdreadSized(fd, xs);
}

inline void fdwrite(int fd, const char* x, size_t len) {
  size_t i = 0;
  while (i < len) {
    ssize_t c = write(fd, x + i, len - i);
    if (c < 0) {
      throw std::runtime_error("Couldn't write to pipe: " + std::string(strerror(errno)));
    }
    i += c;
  }
}

inline void fdwrite(int fd, const unsigned char* x, size_t len) {
  fdwrite(fd, reinterpret_cast<const char*>(x), len);
}

inline void fdwrite(int fd, char x) {
  fdwrite(fd, reinterpret_cast<char*>(&x), sizeof(char));
}

inline void fdwrite(int fd, uint8_t x) {
  fdwrite(fd, reinterpret_cast<char*>(&x), sizeof(uint8_t));
}

inline void fdwrite(int fd, int x) {
  fdwrite(fd, reinterpret_cast<char*>(&x), sizeof(int));
}

inline void fdwrite(int fd, uint32_t x) {
  fdwrite(fd, reinterpret_cast<char*>(&x), sizeof(uint32_t));
}

inline void fdwrite(int fd, size_t x) {
  fdwrite(fd, reinterpret_cast<char*>(&x), sizeof(size_t));
}

inline void fdwrite(int fd, const std::string& x) {
  fdwrite(fd, x.size());
  fdwrite(fd, x.data(), x.size());
}

template <typename T>
inline void fdwrite(int fd, const std::vector<T>& xs) {
  fdwrite(fd, xs.size());
  if (!xs.empty()) fdwrite(fd, &xs[0], xs.size());
}

// What compiled code does when a read or a write on a descriptor fails
// (fdRead*/fdReadBlockLen/fdWrite*, the readFrom/writeTo of the prelude).
//
// It throws. A value is never made up for bytes that did not arrive.
//
// The owner of a descriptor can instead ask for failures on it to be kept for
// it to collect: between deferFDFailures(fd) and stopDeferringFDFailures(fd) a
// failed read is filled with zeros and a failed write is dropped, the failure
// is recorded, and unmarkBadFD(fd) reports and clears the record. An owner
// that defers must call unmarkBadFD after each decode and before it uses what
// was decoded, and must stop deferring before it closes the descriptor.
// hobbes::Client does this for its socket, because its readers and writers
// run in compiled code with no frame of the Client around them.
//
// Refusals of what was read (a length out of range, a tag that names no
// constructor) throw whether or not failures are deferred.
void deferFDFailures(int fd);
void stopDeferringFDFailures(int fd);

// true iff a failure was recorded for 'fd' since it was last asked about;
// always false for a descriptor whose failures are not deferred
bool unmarkBadFD(int fd);

// Serve the BlockCodec descriptor primitives (fdRead*/fdReadBlockLen/fdWrite*,
// the readFrom/writeTo of compiled code) for one descriptor from memory, on
// the installing thread, instead of from the descriptor itself.
//
// Reads take bytes from [in + inPos, in + inLen). A read that wants more than
// is there records the total it needs in 'needAtLeast' and calls 'refill',
// which may update in/inLen (keeping inPos) and return true to try again. If
// there is no refill, or it returns false, the read throws
// FDMemoryChannelUnderrun. It does not zero-fill and carry on, as a failed
// descriptor read does, so no decoded value is ever made from missing bytes.
// Writes are appended to 'out'.
//
// 'malformed', if there is one, is called when what was read cannot be
// accepted (an array length out of range), before the read throws.
//
// Either callback may also not return at all, and leave the read by other
// means (siglongjmp, a switch of stack). One called from compiled code has to
// where an exception cannot be unwound through compiled frames (macOS), and
// the read primitives hold nothing a destructor would release so that it can.
struct FDMemoryChannel {
  int         fd = -1;
  const char* in = nullptr;
  size_t      inLen = 0;
  size_t      inPos = 0;
  size_t      needAtLeast = 0;
  std::string out;
  std::function<bool(FDMemoryChannel*)> refill;
  std::function<void(FDMemoryChannel*)> malformed;
};

struct FDMemoryChannelUnderrun : public std::runtime_error {
  FDMemoryChannelUnderrun() : std::runtime_error("input ended before a value was fully read") { }
};

// install a channel on this thread (nullptr for none); returns the previous one
FDMemoryChannel* setFDMemoryChannel(FDMemoryChannel*);

}

#endif

