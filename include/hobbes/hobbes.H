
#ifndef HOBBES_MAIN_HPP_INCLUDED
#define HOBBES_MAIN_HPP_INCLUDED

#include <hobbes/eval/cc.H>
#include <hobbes/eval/cmodule.H>
#include <hobbes/events/events.H>
#include <hobbes/ipc/prepl.H>
#include <hobbes/lang/tylift.H>
#include <hobbes/read/parser.H>
#include <hobbes/reflect.H>
#include <hobbes/util/ptr.H>
#include <hobbes/util/region.H>

#include <llvm/ADT/SmallString.h>
#include <llvm/ADT/StringMap.h>

namespace hobbes {

// type aliases for common types
DEFINE_TYPE_ALIAS_AS(timespanT, timespan, int64_t);

inline uint64_t microseconds(const timespanT &ts) { return ts.value; }
inline uint64_t milliseconds(const timespanT &ts) {
  return microseconds(ts) / 1000;
}
inline uint64_t seconds(const timespanT &ts) { return milliseconds(ts) / 1000; }

DEFINE_TYPE_ALIAS_AS(timeT, time, int64_t);
DEFINE_TYPE_ALIAS_AS(datetimeT, datetime, int64_t);

datetimeT now();
datetimeT truncDate(datetimeT);
timeT truncTime(datetimeT);
datetimeT datetimeAt(datetimeT, timeT);
timespanT gmtoffset(datetimeT);

// allocate some memory in the calling thread's memory pool
char *memalloc(size_t, size_t);

// Process-wide limits on allocations whose size is named by untrusted input.
// They can be set at any time, from any thread; a decode already under way
// may use either value.
//
// maxBlockCodecArrayBytes bounds one array header decoded by BlockCodec
// (readFrom: the process IPC and net REPL codecs). The length read from the
// peer, times the in-memory size of the element type (counted as 1 if it is
// 0), may not exceed it, so the elements allocated for that header take no
// more than this whatever the element type is. A length above it is refused
// (see "Networking" in README.md for what a refusal does).
//   - the default, 2 GiB, admits every array of elements of up to 8 bytes
//     that the earlier fixed cap of 2^28 elements did;
//   - 0 admits only empty arrays;
//   - SIZE_MAX in effect disables the limit: only a negative length, or one
//     whose byte size cannot be represented, is then refused.
// It is NOT a bound on a message. Each nested array header is checked on its
// own, so a message can name up to the limit once per header it carries; an
// array of anything but primitives is allocated before its elements arrive
// (as is every array read from a file descriptor); and an element may occupy
// far more memory than it takes on the wire.
//
// maxDecompressBytes bounds the output length that 'decompress' will allocate
// for, as read from its input's header. Input that claims more gets an empty
// array back, not an error. The default is 256 MiB; 0 means that only an
// empty output is produced; SIZE_MAX in effect disables the limit (a claimed
// length above LONG_MAX still gets an empty array).
size_t maxBlockCodecArrayBytes();
void setMaxBlockCodecArrayBytes(size_t);
size_t maxDecompressBytes();
void setMaxDecompressBytes(size_t);

// How deeply unifying two types, and substituting into one, may recurse: about
// once for each level that the type nests. A type past it is refused with a
// std::runtime_error, where it would otherwise go on until the native stack ran
// out, which ends the process and can't be caught. Like the limits above it is
// process-wide and can be set at any time, from any thread; inference already
// under way is held to the new value from its next step.
//   - the default, 2000, is far above the nesting of types in ordinary use;
//   - it isn't checked against the stack there is. A value set too high for the
//     smallest stack that types are inferred on brings back the crash: raise it
//     only with the stack size of every such thread in mind;
//   - 0 refuses every type, so that nothing compiles (it isn't "no limit").
// Types read by 'decode' have a nesting limit of their own (maxDecodeNesting in
// hobbes/util/codec.H), which this doesn't change: a lower limit here can refuse
// a type that was decoded, and a higher one doesn't let a deeper one be decoded.
size_t maxInferenceRecursionDepth();
void setMaxInferenceRecursionDepth(size_t);

// string representations, I/O
const array<char> *makeString(const std::string &x);
std::string makeStdString(const array<char> *x);

const array<char> *makeString(region &m, const char *s);
const array<char> *makeString(region &m, const std::string &s);
const array<char> *makeString(region &m, const char *s, size_t len);
const array<char> *makeString(const char *s, size_t len);

inline std::ostream &operator<<(std::ostream &out, const array<char> *x) {
  out.write(x->data, x->size);
  return out;
}

// allocate an array at some type, with some length
template <typename T> array<T> *defInitArray(array<T> *xs) {
  if (xs->size > 0) {
    new (xs->data) T[xs->size];
  }
  return xs;
}

// a negative length is refused here rather than left to the size check, which
// sees it as a large unsigned count and, for small enough element types, can
// let it through (with 1-byte elements, any n <= -9 makes a representable size)
inline void requireArrayLength(long n) {
  if (n < 0) {
    throw std::runtime_error("array length is negative: " + std::to_string(n));
  }
}

template <typename T> array<T> *makeArray(region &m, long n) {
  requireArrayLength(n);
  array<T> *r = reinterpret_cast<array<T> *>(
      m.malloc(checkedArrayAllocSize(n, sizeof(T)),
               std::max<size_t>(sizeof(long), alignof(T))));
  r->size = n;
  return defInitArray<T>(r);
}

template <typename T> array<T> *makeArray(long n) {
  requireArrayLength(n);
  array<T> *r = reinterpret_cast<array<T> *>(
      memalloc(checkedArrayAllocSize(n, sizeof(T)),
               std::max<size_t>(sizeof(long), alignof(T))));
  r->size = n;
  return defInitArray<T>(r);
}

// allocate ... something
template <typename T, typename... Args> T *make(const Args &...args) {
  return new (memalloc(sizeof(T), alignof(T))) T(args...);
}

// resets the thread-local memory pool for expressions
//   (subsequent allocations will reuse previously-used memory)
void resetMemoryPool();

// reset the thread-local memory pool when this object goes out of scope
class scoped_pool_reset {
public:
  ~scoped_pool_reset();
};

// shows a description of all active memory regions
std::string showMemoryPool();

// the region that this thread allocates from now
region& threadRegion();

// control the set of regions used for dynamic allocation
size_t addThreadRegion(const std::string &, region *);
size_t findThreadRegion(const std::string &);
void removeThreadRegion(size_t);
size_t setThreadRegion(size_t);

} // namespace hobbes

#endif
