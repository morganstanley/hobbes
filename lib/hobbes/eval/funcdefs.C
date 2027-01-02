#include <hobbes/eval/funcdefs.H>
#include <limits>
#include <hobbes/util/region.H>
#include <hobbes/hobbes.H>

#include <hobbes/db/file.H>
#include <hobbes/lang/pat/regex.H>
#include <hobbes/util/perf.H>
#include <hobbes/util/time.H>
#include <hobbes/util/codec.H>
#include <hobbes/util/stream.H>

#include <algorithm>
#include <atomic>
#include <map>
#include <mutex>
#include <cmath>
#include <stack>
#include <iostream>
#include <iomanip>
#include <pthread.h>
#include <strings.h>
#include <zlib.h>

namespace hobbes {

static __thread region* threadRegionp = nullptr;

// a region in the thread's list is either made by this machinery (the scratch
// region, and anything from makeMemRegion) or handed in by address from a
// caller who keeps ownership (addThreadRegion is called with the addresses of
// member variables -- see series.C and jitcc.C). Only the former are ours to
// free when the thread goes away.
struct NamedRegion {
  std::string name;
  region*     r     = nullptr;
  bool        owned = false;
  NamedRegion() = default;
  NamedRegion(const std::string& name, region* r, bool owned) : name(name), r(r), owned(owned) { }
};
using Regions = std::vector<NamedRegion>;
static __thread Regions* threadRegionsp = nullptr;
static __thread size_t   currentRegion = 0;

// evaluation memory is transaction-scoped and reclaimed in bulk, so nothing
// releases a thread's regions along the way -- but the thread's death is the
// end of every transaction it will ever run, and a region that outlives its
// thread is unreachable memory, not a fast one. Registering a TSD destructor
// on the thread's first allocation frees the regions this machinery made
// when the thread exits. The destructor runs in the exiting thread, so the
// __thread variables above are still its own; they are nulled so that a
// later-running destructor of some other key that evaluates hobbes gets a
// fresh region (pthread then runs another destructor pass to collect it,
// bounded by PTHREAD_DESTRUCTOR_ITERATIONS). The main thread is deliberately
// left alone: exit() does not run TSD destructors for it, which suits us --
// freeing at process exit buys nothing and shutdown ordering against LLVM
// statics is treacherous.
static pthread_key_t  regionCleanupKey;
static pthread_once_t regionCleanupKeyOnce = PTHREAD_ONCE_INIT;

static void releaseThreadRegions(void*) {
  if (threadRegionsp != nullptr) {
    for (const auto& nr : *threadRegionsp) {
      if (nr.owned) {
        delete nr.r;
      }
    }
    delete threadRegionsp;
    threadRegionsp = nullptr;
    threadRegionp  = nullptr;
  }
}

static void makeRegionCleanupKey() {
  pthread_key_create(&regionCleanupKey, &releaseThreadRegions);
}

region& threadRegion() {
  if (threadRegionp == nullptr) {
    threadRegionp  = new region(32768 /* min page size = 32K */);
    threadRegionsp = new Regions();
    threadRegionsp->push_back(NamedRegion("scratch", threadRegionp, true /*owned*/));
    currentRegion = 0;

    pthread_once(&regionCleanupKeyOnce, &makeRegionCleanupKey);
    pthread_setspecific(regionCleanupKey, threadRegionsp);
  }
  return *threadRegionp;
}

static Regions& threadRegions() {
  if (threadRegionsp == nullptr) {
    threadRegion();
  }
  return *threadRegionsp;
}

size_t addThreadRegion(const std::string& n, region* r) {
  Regions& rs = threadRegions();
  rs.push_back(NamedRegion(n, r, false /*caller keeps ownership*/));
  return rs.size() - 1;
}

size_t findThreadRegion(const std::string& n) {
  const Regions& rs = threadRegions();
  for (size_t i = 0; i < rs.size(); ++i) {
    if (rs[i].name == n) {
      return i;
    }
  }
  return -1;
}

void removeThreadRegion(size_t n) {
  // removal only takes the region out of the list -- data allocated from it
  // stays valid, and an owned region removed here is no longer tracked, so it
  // lives until the process does (as every region did before thread-exit
  // cleanup existed)
  Regions& rs = threadRegions();
  if (n == rs.size()-1) {
    rs.resize(n);
  } else if (n < rs.size()) {
    rs[n].r     = nullptr;
    rs[n].owned = false;
  }
}

size_t setThreadRegion(size_t n) {
  const Regions& rs = threadRegions();
  if (n < rs.size()) {
    threadRegionp = rs[n].r;
  } else {
    throw std::runtime_error("Invalid region : " + str::from(n));
  }

  size_t r = currentRegion;
  currentRegion = n;
  return r;
}

size_t makeMemRegion(const array<char>* n) {
  Regions& rs = threadRegions();
  rs.push_back(NamedRegion(makeStdString(n), new region(32768), true /*owned*/));
  return rs.size() - 1;
}

char* memalloc(size_t n, size_t asz) {
  return reinterpret_cast<char*>(threadRegion().malloc(n, asz));
}

char* memallocz(size_t n, size_t asz) {
  char* r = reinterpret_cast<char*>(threadRegion().malloc(n, asz));
  memset(r, 0, n);
  return r;
}

DEFINE_STRUCT(RegionState,
  (const array<char>*, name),
  (size_t,             id),
  (size_t,             allocated),
  (size_t,             used),
  (size_t,             wasted)
);

array<RegionState>* getMemoryPool() {
  const Regions& tr = threadRegions();

  array<RegionState>* rsa = makeArray<RegionState>(tr.size());

  for (size_t i = 0; i < tr.size(); ++i) {
    RegionState& rs = rsa->data[i];
    
    rs.name = makeString(tr[i].name);
    rs.id   = i;

    if (const region* r = tr[i].r) {
      rs.allocated = r->allocated();
      rs.used      = r->used();
      rs.wasted    = r->wasted();
    } else {
      rs.allocated = static_cast<size_t>(-1);
      rs.used      = static_cast<size_t>(-1);
      rs.wasted    = static_cast<size_t>(-1);
    }
  }
  return rsa;
}

std::string showMemoryPool() {
  str::seqs tbl;
  tbl.resize(5);
  tbl[0].push_back("name");
  tbl[1].push_back("id");
  tbl[2].push_back("allocated");
  tbl[3].push_back("used");
  tbl[4].push_back("wasted");
  
  const Regions& rs = threadRegions();
  for (size_t i = 0; i < rs.size(); ++i) {
    tbl[0].push_back(rs[i].name);
    tbl[1].push_back(str::from(i));
    if (const region* r = rs[i].r) {
      tbl[2].push_back(str::showDataSize(r->allocated()));
      tbl[3].push_back(str::showDataSize(r->used()));
      tbl[4].push_back(str::showDataSize(r->wasted()));
    } else {
      tbl[2].push_back("<defunct>");
      tbl[3].push_back("<defunct>");
      tbl[4].push_back("<defunct>");
    }
  }
  return str::showRightAlignedTable(tbl);
}

void printMemoryPool() {
  std::cout << showMemoryPool() << std::flush;
}

void resetMemoryPool() {
  threadRegion().clear();
}

void clearMemoryPool() {
  threadRegion().clear();
}

void abortAtMemUsage(size_t maxsz) {
  threadRegion().abortAtMemCeiling(maxsz);
}

scoped_pool_reset::~scoped_pool_reset() {
  resetMemoryPool();
}

const array<char>* makeString(region& m, const char* s, size_t len) {
  // sizeof(long) + len wraps for a len near SIZE_MAX, giving a small block the
  // memcpy then overruns; the shared checker refuses a length that cannot be
  // represented (same family as makeArray, STRFR-434031)
  auto* r = reinterpret_cast<array<char>*>(m.malloc(checkedArrayAllocSize(len, sizeof(char))));
  r->size = len;
  memcpy(r->data, s, len);
  return r;
}

const array<char>* makeString(region& m, const char* s) {
  return makeString(m, s, strlen(s));
}

const array<char>* makeString(region& m, const std::string& s) {
  return makeString(m, s.data(), s.size());
}

const array<char>* makeString(const char* s, size_t len) {
  return makeString(threadRegion(), s, len);
}

const array<char>* makeString(const std::string& x) {
  return makeString(x.data(), x.size());
}

std::string makeStdString(const array<char>* x) {
  return std::string(x->data, x->size);
}

template <typename T>
  struct maybe {
    using ty = variant<unit, T>;

    static const maybe<T>::ty* nothing() {
      return new (memalloc(sizeof(ty), alignof(ty))) ty(unit());
    }

    static const maybe<T>::ty* just(const T& x) {
      return new (memalloc(sizeof(ty), alignof(ty))) ty(x);
    }
  };

const array<char>* showChar(char c) {
  return makeString("'" + str::from(c) + "'");
}

const maybe<char>::ty* readChar(const array<char>* x) {
  if (x->size == 3 && x->data[0] == '\'' && x->data[2] == '\'') {
    return maybe<char>::just(x->data[1]);
  } else {
    return maybe<char>::nothing();
  }
}

const array<char>* showByteV(unsigned char b) {
  return makeString(str::hex(b));
}

const array<char>* showByte(unsigned char b) {
  return makeString("0X" + str::hex(b));
}

const maybe<unsigned char>::ty* readByte(const array<char>* x) {
  if (x->size == 4 && x->data[0] == '0' && x->data[1] == 'X' && str::isNyb(x->data[2]) && str::isNyb(x->data[3])) {
    return maybe<unsigned char>::just(str::denyb(x->data[2]) * 16 + str::denyb(x->data[3]));
  } else {
    return maybe<unsigned char>::nothing();
  }
}

template <typename T>
  const typename maybe<T>::ty* readISV(const array<char>* x) {
    T r;
    if (str::to(&x->data[0], &x->data[0] + x->size, &r)) {
      return maybe<T>::just(r);
    } else {
      return maybe<T>::nothing();
    }
  }

template <>
  const typename maybe<int128_t>::ty* readISV<int128_t>(const array<char>* x) {
    const std::string numbers = [x] {
      const int suffix_digit = *(x->data + x->size - 1) == 'H' ? 1 : 0;
      return std::string(x->data, x->data + x->size - suffix_digit);
    }();
    int128_t r;
    if (readInt128(numbers, &r)) {
      return maybe<int128_t>::just(r);
    } else {
      return maybe<int128_t>::nothing();
    }
  }

const array<char>* showShort(short s) {
  return makeString(str::from(s) + "S");
}

const maybe<short>::ty* readShort(const array<char>* x) {
  return readISV<short>(x);
}

const array<char>* showInt(int x) {
  return makeString(str::from(x));
}

const maybe<int>::ty* readInt(const array<char>* x) {
  return readISV<int>(x);
}

const array<char>* showLong(long x) {
  return makeString(str::from(x));
}

const array<char>* showInt128(int128_t x) {
  std::ostringstream ss;
  printInt128(ss, x);
  return makeString(ss.str());
}

const maybe<int128_t>::ty* readInt128(const array<char>* x) {
  return readISV<int128_t>(x);
}

const maybe<long>::ty* readLong(const array<char>* x) {
  return readISV<long>(x);
}

// The precision comes from a setting that a program can make anything. What is
// written is about that many characters, so without a limit one number could
// take gigabytes (17 significant digits are enough to tell any two doubles
// apart).
static int shownPrecision(int p) {
  return std::min(p, 64);
}

const array<char>* showFloat(float x, int p) {
  if (p <= 0) {
    return makeString(str::from(x)+"f");
  } else {
    std::ostringstream ss;
    ss.precision(shownPrecision(p));
    ss << x;
    return makeString(ss.str()+"f");
  }
}

const maybe<float>::ty* readFloat(const array<char>* x) {
  return readISV<float>(x);
}

const array<char>* showDouble(double x, int p) {
  std::ostringstream ss;
  if (p > 0) {
    ss << std::setiosflags(std::ios::fixed);
    ss.precision(shownPrecision(p));
  }
  ss << x;
  return makeString(ss.str());
}

const maybe<double>::ty* readDouble(const array<char>* x) {
  return readISV<double>(x);
}

const array<char>* showString(std::string* x) {
  return makeString("\"" + *x + "\"");
}

static const array<char>* hobbesStringLiteral(const array<char>* input) {
  std::string literal;
  literal.reserve(input->size);
  literal += '"';
  for (size_t i = 0; i < input->size; ++i) {
    const auto byte = static_cast<unsigned char>(input->data[i]);
    switch (byte) {
    case '"':  literal += "\\\""; break;
    case '\\': literal += "\\\\"; break;
    case '\n': literal += "\\n"; break;
    case '\r': literal += "\\r"; break;
    case '\t': literal += "\\t"; break;
    default:
      if (byte < 0x20 || byte > 0x7e) {
        literal += "\\x";
        literal += str::hex(byte);
      } else {
        literal += static_cast<char>(byte);
      }
    }
  }
  literal += '"';
  return makeString(literal);
}

const array<char>* showTimespanV(timespanT x) {
  return makeString(showTimespan(x.value));
}

const array<char>* showTimeV(timeT x) {
  return makeString(showTime(x.value));
}

const array<char>* showDateTimeV(datetimeT x) {
  return makeString(showDateTime(x.value));
}

inline std::string showUS(int64_t us) {
  return
   ((us < 10)     ? "00000" :
    (us < 100)    ? "0000"  :
    (us < 1000)   ? "000"   :
    (us < 10000)  ? "00"    :
    (us < 100000) ? "0"     :
                    "")
   + str::from(us);
}

const array<char>* formatTimeV(const array<char>* fmt, long tus) {
  int64_t s   = tus / (1000 * 1000);
  int64_t us  = tus % (1000 * 1000);
  std::string sfmt = str::replace<char>(makeStdString(fmt), "%us", showUS(us));
  // a tm and a buffer of our own, so that threads formatting times at once can't read each other's
  // (the buffer starts empty and stays terminated: strftime does not say what it leaves there
  //  when the result doesn't fit)
  tm   t;
  char buf[256];
  memset(buf, 0, sizeof(buf));
  if (localTime(static_cast<time_t>(s), &t)) {
    strftime(buf, sizeof(buf), sfmt.c_str(), &t);
    buf[sizeof(buf) - 1] = '\0';
  }
  return makeString(buf);
}

const array<char>* formatDateTime(const array<char>* fmt, datetimeT x) {
  return formatTimeV(fmt, x.value);
}

datetimeT now() {
  return datetimeT(time() / 1000);
}

datetimeT truncDate(datetimeT t) {
  return datetimeT(dateFromDateTime(t.value));
}

timeT truncTime(datetimeT t) {
  return timeT(timeFromDateTime(t.value));
}

datetimeT datetimeAt(datetimeT dt, timeT t) {
  return datetimeT(dateFromDateTime(dt.value) + (timeFromDateTime(t.value) - mkTime(0,0,0,0)));
}

DEFINE_STRUCT(CTM,
  (int, usec),
  (int, sec),
  (int, min),
  (int, hour),
  (int, mday),
  (int, mon),
  (int, year),
  (int, wday),
  (int, yday),
  (int, isdst)
);

const CTM* mkCTM(int usec, const tm& xtm) {
  CTM* r = make<CTM>();
  r->usec  = usec;
  r->sec   = xtm.tm_sec;
  r->min   = xtm.tm_min;
  r->hour  = xtm.tm_hour;
  r->mday  = xtm.tm_mday;
  r->mon   = xtm.tm_mon;
  r->year  = xtm.tm_year;
  r->wday  = xtm.tm_wday;
  r->yday  = xtm.tm_yday;
  r->isdst = xtm.tm_isdst;
  return r;
}

const CTM* hlocaltime(datetimeT x) {
  static const size_t USECS = 1000*1000;
  time_t xt = x.value / USECS;
  struct tm xtm;
  if (!localTime(xt, &xtm)) {
    memset(&xtm, 0, sizeof(xtm)); // no such local time: all fields zero
  }
  return mkCTM(x.value % USECS, xtm);
}

const CTM* hgmtime(datetimeT x) {
  static const size_t USECS = 1000*1000;
  time_t xt = x.value / USECS;
  struct tm xtm;
  if (gmtime_r(&xt, &xtm) == nullptr) {
    memset(&xtm, 0, sizeof(xtm)); // no such time: all fields zero
  }
  return mkCTM(x.value % USECS, xtm);
}

timespanT gmtoffset(datetimeT x) {
  time_t xt = x.value / (1000*1000);
  struct tm xtm;
  if (!localTime(xt, &xtm)) {
    return 0; // no such local time
  }
  return xtm.tm_gmtoff * (1000*1000);
}

std::ostringstream& stdoutBuffer() {
  static std::ostringstream ss;
  return ss;
}

void stdoutBufferSwap(std::ostream* os) {
  static std::streambuf* b = std::cout.rdbuf();
  if (os != nullptr) {
    std::cout.rdbuf(os->rdbuf());
  } else {
    std::cout.rdbuf(b);
  }
}

void captureStdout() {
  stdoutBufferSwap(&stdoutBuffer());
}

const array<char>* releaseStdout() {
  const array<char>* result = makeString(stdoutBuffer().str());
  stdoutBuffer().str("");
  stdoutBufferSwap(nullptr);
  return result;
}

void putStr(array<char>* x) {
  std::cout.write(x->data, x->size);
}

size_t cstrlen(char* x) {
  return strlen(x);
}

// A C string has no length but where its terminator is, so the index is
// compared with that: the bytes before it are looked through for a
// terminator, and an index at or past one is refused in place of reading
// whatever follows the string. That makes one read take time in the index.
// (As for stdstrelem in func.C, this is a function that is called, and the
// comparison is made whatever cc::checkArrayBounds says.)
char cstrelem(char* x, size_t i) {
  if (static_cast<long>(i) < 0) {
    throw std::runtime_error("Array index out of range: " + std::to_string(static_cast<long>(i)) + " in a C string");
  }
  const size_t len = strnlen(x, i + 1);
  if (len <= i) {
    throw std::runtime_error("Array index out of range: " + std::to_string(i) + " in a C string of length " + std::to_string(len));
  }
  return x[i];
}

// An element of what a pointer and a length describe: the index is compared
// with the length that came with the pointer. Whether that length is true of
// what the pointer points at is for whoever paired them to have got right.
char cptrelem(char* x, long len, long i) {
  if (static_cast<unsigned long>(i) >= static_cast<unsigned long>(len < 0 ? 0 : len)) {
    throw std::runtime_error("Array index out of range: " + std::to_string(i) + " in an array of length " + std::to_string(len));
  }
  return x[i];
}

long strsize(std::string* s) {
  return s->size();
}

char strelem(std::string* s, long i) {
  return (*s)[i];
}

void stdstringAssign(std::string* lhs, array<char>* rhs) {
  lhs->assign(rhs->data, rhs->size);
}

double random(double low, double high) {
  return low + ((high - low) * (static_cast<double>(rand()) / static_cast<double>(RAND_MAX)));
}

long lrand(long low, long high) { return low + (rand() % (high - low)); }
long lceil(double x) { return ceil(x); }
long lfloor(double x) { return floor(x); }
long truncd(double x) { return x; }

double dsqrt(double x) { return sqrt(x); }
double dlog(double x) { return log(x); }
double dfabs(double x) { return fabs(x); }

// newArray's length is an ordinary runtime long -- it can be negative, or
// large enough that multiplying it by the element size wraps. Either way the
// allocation comes out small while the array header records the full claimed
// length, so every later index reads or writes past the buffer. Compute the
// byte size here, where it can be refused, rather than in generated code
// where a wrapped product is indistinguishable from a small one.
long checkedArrayByteSize(long len, long esz) {
  const long hdr = static_cast<long>(sizeof(long));

  if (len < 0) {
    throw std::runtime_error("Cannot allocate an array of negative length: " + str::from(len));
  }
  if (esz != 0 && len > (std::numeric_limits<long>::max() - hdr) / esz) {
    throw std::runtime_error(
      "Array allocation size is not representable: " + str::from(len) +
      " elements of " + str::from(esz) + " bytes");
  }
  return hdr + len * esz;
}

// the byte size of concatenating two arrays. The element counts c0/c1 come
// from the operands' own length headers, which an array loaded from a crafted
// db file -- or set with unsafeSetLength -- controls, so their sum can wrap
// before it is ever multiplied by the element size (STRFR-433969). Add under a
// check of its own, then defer to checkedArrayByteSize for the product.
long checkedArrayConcatByteSize(long c0, long c1, long esz) {
  if (c0 < 0 || c1 < 0) {
    throw std::runtime_error(
      "Cannot concatenate arrays of negative length: " + str::from(c0) + " + " + str::from(c1));
  }
  if (c0 > std::numeric_limits<long>::max() - c1) {
    throw std::runtime_error(
      "Concatenated array length is not representable: " + str::from(c0) + " + " + str::from(c1));
  }
  return checkedArrayByteSize(c0 + c1, esz);
}

// xs[i] and xs[i] <- v compare i with the length of xs in the code compiled
// for them (cexpr.C, checkArrayIndex), and come here when i is not an index
// of xs, so that the read or write that would have followed does not happen
[[noreturn]] void failArrayIndex(const array<char>* file, long line, long i, long len) {
  std::ostringstream ss;
  ss << "Array index out of range: " << i << " in an array of length " << len;
  const std::string f = makeStdString(file);
  if (!f.empty()) {
    ss << " at " << f << ":" << line;
  }
  throw std::runtime_error(ss.str());
}

// An integer division or remainder compares its divisor with zero in the
// code compiled for it (jitcc::checkDivisor), and comes here when it is zero,
// so that the division, which has no result, does not happen
static std::string atSource(const array<char>* file, long line) {
  const std::string f = makeStdString(file);
  if (f.empty()) {
    return "";
  }
  std::ostringstream ss;
  ss << " at " << f << ":" << line;
  return ss.str();
}

[[noreturn]] void failDivideByZero(const array<char>* file, long line) {
  throw std::runtime_error("Division by zero" + atSource(file, line));
}

// and here when the least number of a signed type is divided by -1: the
// result would be one more than the greatest number of the type
[[noreturn]] void failDivideOverflow(const array<char>* file, long line) {
  throw std::runtime_error("Division overflows: the least number of its type divided by -1" + atSource(file, line));
}

// A shift compares its distance with the number of bits of the value it
// shifts (jitcc::checkShift), and comes here for a distance that is negative
// or is not less than that number
[[noreturn]] void failShiftDistance(const array<char>* file, long line, long n, long bits) {
  std::ostringstream ss;
  ss << "Shift distance out of range: " << n << " for a value of " << bits << " bits" << atSource(file, line);
  throw std::runtime_error(ss.str());
}

// the label for a number of a penum: numbers is in order, and labels has one more at the end, for any other number
const array<char>* penumLabel(long n, const array<long>* numbers, const array<const array<char>*>* labels) {
  const long* e = numbers->data + numbers->size;
  const long* i = std::lower_bound(numbers->data, e, n);
  return labels->data[(i != e && *i == n) ? static_cast<size_t>(i - numbers->data) : numbers->size];
}

// saacopy(dst, src, n) compares n with the lengths of dst and of src in the
// code compiled for it (jitcc::checkCount), and comes here when either has
// fewer than n elements, so that the copy does not happen
[[noreturn]] void failArrayCount(const array<char>* file, long line, long n, long len) {
  std::ostringstream ss;
  ss << "Array length out of range: " << n << " elements of an array of length " << len;
  const std::string f = makeStdString(file);
  if (!f.empty()) {
    ss << " at " << f << ":" << line;
  }
  throw std::runtime_error(ss.str());
}

// refuse a bitvec whose first byte (how many bits of its last byte are in use) doesn't fit the bytes it has
[[noreturn]] static long invalidBitvec(long bytes, long header) {
  throw std::runtime_error("Not a valid bitvec: header (" + str::from(header) + ") does not describe its " + str::from(bytes) + " byte(s)");
}

void dbglog(const std::string&);
[[noreturn]] void failvarmatch(const array<char>* file, size_t line, const array<char>* txt, char* addr) {
  std::ostringstream ss;
  ss << "FATAL ERROR: Unexpected variant match failure on " << reinterpret_cast<void*>(addr) << " at " << makeStdString(file) << ":" << line << " ('" << makeStdString(txt) << "')";
  dbglog(ss.str());
  std::cerr << ss.str() << std::endl;
  throw std::runtime_error(ss.str());
}

[[noreturn]] void failglobalref(const array<char>* vname) {
  throw std::runtime_error("Variable has no value (its definition failed): " + makeStdString(vname));
}

void dumpBytes(char* d, long len) {
  for (long i = 0; i < len; ++i) {
    std::cout << str::hex(static_cast<unsigned char>(d[i])) << " ";
  }
  std::cout << std::endl;
}

// support fd reading/writing
//
// A descriptor read or write that fails throws, so that the failure reaches
// whoever asked for the value. The one exception is a descriptor whose owner
// has said it will ask afterwards (deferFDFailures, codec.H): for that one the
// failure is recorded, a failed read is filled with zeros, and the owner
// collects the record with unmarkBadFD before it uses what was decoded.
//
// The record is kept per registered descriptor, for every thread, and goes
// when the owner stops deferring. So a mark cannot outlive the descriptor it
// was made for and be found later on another one with the same number.
namespace {
struct DeferredFDFailures {
  std::mutex         mutex;
  std::map<int,bool> failed; // descriptor -> has a failure been recorded?
};

DeferredFDFailures& deferredFDFailures() {
  static auto* d = new DeferredFDFailures;
  return *d;
}

// record a failure on 'fd' if its owner defers them, else say that it does not
bool deferFDFailure(int fd) {
  DeferredFDFailures& d = deferredFDFailures();
  std::lock_guard<std::mutex> lock(d.mutex);
  auto f = d.failed.find(fd);
  if (f == d.failed.end()) {
    return false;
  }
  f->second = true;
  return true;
}
}

void deferFDFailures(int fd) {
  DeferredFDFailures& d = deferredFDFailures();
  std::lock_guard<std::mutex> lock(d.mutex);
  d.failed[fd] = false;
}

void stopDeferringFDFailures(int fd) {
  DeferredFDFailures& d = deferredFDFailures();
  std::lock_guard<std::mutex> lock(d.mutex);
  d.failed.erase(fd);
}

bool unmarkBadFD(int fd) {
  DeferredFDFailures& d = deferredFDFailures();
  std::lock_guard<std::mutex> lock(d.mutex);
  auto f = d.failed.find(fd);
  if (f == d.failed.end() || !f->second) {
    return false;
  }
  f->second = false;
  return true;
}

// the channel installed by setFDMemoryChannel, if any (see codec.H)
static thread_local FDMemoryChannel* fdMemoryChannel = nullptr;

FDMemoryChannel* setFDMemoryChannel(FDMemoryChannel* ch) {
  FDMemoryChannel* prev = fdMemoryChannel;
  fdMemoryChannel = ch;
  return prev;
}

static FDMemoryChannel* memoryChannelFor(int fd) {
  FDMemoryChannel* ch = fdMemoryChannel;
  return (ch != nullptr && ch->fd == fd) ? ch : nullptr;
}

// NOTE: a channel's refill and malformed callbacks may not return (codec.H):
// the net REPL's leave by siglongjmp, straight over the frames of whichever of
// awaitChannelBytes, readFromChannel, readOrMark, fdRead<T>, fdReadBlockLen,
// fdReadBlockLenOf, refuseBlockValue and fdRejectBlockTag called them, and
// over the compiled code that called those. So none of these functions may
// hold a local with a destructor (a std::string, a lock, ...) across a call
// that can reach a callback: it would never run. That includes the text of
// an error: a refusal tells the channel first and only then, if the callback
// came back, builds the message it throws.
static void awaitChannelBytes(FDMemoryChannel* ch, size_t end) {
  while (ch->inLen < end) {
    ch->needAtLeast = end;
    if (!ch->refill || !ch->refill(ch)) {
      throw FDMemoryChannelUnderrun();
    }
  }
}

static void readFromChannel(FDMemoryChannel* ch, char* b, size_t sz) {
  awaitChannelBytes(ch, ch->inPos + sz);
  if (sz != 0) {
    memcpy(b, ch->in + ch->inPos, sz);
  }
  ch->inPos += sz;
}

// Implemented by net.C for compiled Connect expressions over protected sockets.
bool readProtectedNetREPLClient(int fd, char* data, size_t size);
bool writeProtectedNetREPLClient(int fd, const char* data, size_t size);

void readOrMark(int fd, char* b, size_t sz) {
  if (FDMemoryChannel* ch = memoryChannelFor(fd)) {
    readFromChannel(ch, b, sz);
    return;
  }
  try {
    if (!readProtectedNetREPLClient(fd, b, sz)) fdread(fd, b, sz);
  } catch (...) {
    if (!deferFDFailure(fd)) {
      throw;
    }
    memset(b,0,sz);
  }
}

template <typename T>
  T fdRead(int fd) {
    T x = T();
    readOrMark(fd, reinterpret_cast<char*>(&x), sizeof(T));
    return x;
  }

// the value of a bool is the low bit of its byte (as fdWriteBool sends it), and
// the peer can have set the others, so the byte is read as one and cut to 0 or 1
template <>
  bool fdRead<bool>(int fd) {
    return (fdRead<unsigned char>(fd) & 1) != 0;
  }

namespace {
std::atomic<size_t> blockCodecArrayByteLimit{size_t(1) << 31};
std::atomic<size_t> decompressByteLimit{size_t(256) * 1024 * 1024};

// A value read for BlockCodec that cannot be accepted: let a memory channel
// know, or record it for a descriptor whose owner defers failures. The channel's handler may not return (see
// the note at awaitChannelBytes), so this takes no message and nothing with a
// destructor is alive in it or, by then, in its callers. If it does return,
// the caller throws.
void refuseBlockValue(int fd) {
  if (FDMemoryChannel* ch = memoryChannelFor(fd)) {
    if (ch->malformed) {
      ch->malformed(ch);
    }
  } else {
    deferFDFailure(fd);
  }
}

// the messages are built here, after refuseBlockValue has returned
[[noreturn]] void throwBlockLengthOutOfRange(long n, long elemBytes, size_t limit) {
  throw std::runtime_error(
    "BlockCodec array length is out of range: " + str::from(n) + " elements of " +
    str::from(elemBytes) + " bytes against a limit of " + str::from(limit) + " bytes");
}

[[noreturn]] void throwBlockTagOutOfRange(int tag) {
  throw std::runtime_error("BlockCodec variant tag is out of range: " + str::from(tag));
}
}

size_t maxBlockCodecArrayBytes() { return blockCodecArrayByteLimit.load(std::memory_order_relaxed); }
void setMaxBlockCodecArrayBytes(size_t n) { blockCodecArrayByteLimit.store(n, std::memory_order_relaxed); }
size_t maxDecompressBytes() { return decompressByteLimit.load(std::memory_order_relaxed); }
void setMaxDecompressBytes(size_t n) { decompressByteLimit.store(n, std::memory_order_relaxed); }

// BlockCodec array lengths come directly from the peer and become both an
// allocation size and the bound of readFromIntoArr.  Read this field without
// readOrMark's zero-fill fallback: a short header must stop the decode rather
// than turn into a plausible empty array.  The length times the size of one
// element (sizeOf the element type, given by the prelude, or 1 if that is 0)
// is bounded by maxBlockCodecArrayBytes, so the one allocation made for this
// header is no larger than that whatever the element type -- a record or a
// nested array as much as a primitive.
//
// That is a bound on one header, not on a message: each array nested in
// another is checked on its own, so a message can name the limit once per
// header it carries.
//
// Elements that occupy no memory (unit, a record of units, ...) allocate
// nothing, so the byte bound says nothing about how long a loop over them
// would run; counting each as one byte only keeps the length itself in range.
// The prelude does not loop over them at all (BlockCodec [a], proccodec.hob).
long fdReadBlockLen(int fd, long elemBytes) {
  long n = 0;
  if (FDMemoryChannel* ch = memoryChannelFor(fd)) {
    readFromChannel(ch, reinterpret_cast<char*>(&n), sizeof(n));
  } else {
    try {
      auto* bytes = reinterpret_cast<char*>(&n);
      if (!readProtectedNetREPLClient(fd, bytes, sizeof(n))) fdread(fd, bytes, sizeof(n));
    } catch (...) {
      deferFDFailure(fd);
      throw std::runtime_error("BlockCodec array length is truncated");
    }
  }

  const size_t esz   = static_cast<size_t>(std::max(elemBytes, 1L));
  const size_t limit = maxBlockCodecArrayBytes();
  if (n < 0 || static_cast<size_t>(n) > limit / esz) {
    refuseBlockValue(fd); // may not return
    throwBlockLengthOutOfRange(n, elemBytes, limit);
  }
  return n;
}

// The length of an array whose every element encodes to exactly 'elemBytes'
// bytes. Read from memory, the n elements that follow are then known to be
// n*elemBytes more bytes, and are waited for here, all at once: the channel's
// 'needAtLeast' says where the array ends rather than where its next element
// does, and the array is not allocated before its contents have arrived.
//
// That is only sound if the decode does go on to read that many bytes: a
// channel told to wait for more than its reader needs waits forever, for a
// value that is all there. So the size is the prelude's to give, and it gives
// it for arrays of primitives alone (BlockCodecPrim in proccodec.hob), each
// read by one fdRead<T> of sizeof(T) bytes; an element size no primitive has
// is not waited for. From a descriptor this is fdReadBlockLen.
long fdReadBlockLenOf(int fd, long elemBytes) {
  const long n = fdReadBlockLen(fd, elemBytes);
  if (elemBytes > 0 && elemBytes <= static_cast<long>(sizeof(int128_t))) {
    if (FDMemoryChannel* ch = memoryChannelFor(fd)) {
      awaitChannelBytes(ch, ch->inPos + static_cast<size_t>(n) * static_cast<size_t>(elemBytes));
    }
  }
  return n;
}

// A variant or enumeration tag read for BlockCodec that names no constructor
// of the type being decoded (proccodec.hob, readVarByTag / readEnumByTag).
[[noreturn]] void fdRejectBlockTag(int fd, int tag) {
  refuseBlockValue(fd); // may not return
  throwBlockTagOutOfRange(tag);
}

void writeOrMark(int fd, const char* b, size_t sz) {
  if (FDMemoryChannel* ch = memoryChannelFor(fd)) {
    ch->out.append(b, sz);
    return;
  }
  try {
    if (!writeProtectedNetREPLClient(fd, b, sz)) fdwrite(fd, b, sz);
  } catch (...) {
    if (!deferFDFailure(fd)) {
      throw;
    }
  }
}

template <typename T>
  void fdWrite(int fd, T x) {
    writeOrMark(fd, reinterpret_cast<const char*>(&x), sizeof(T));
  }

// a bool arrives from compiled code with just its low bit defined, and a mask
// on a parameter of type bool gets optimized away, so it is received as a byte
void fdWriteBool(int fd, unsigned char b) {
  fdWrite<unsigned char>(fd, b & 1);
}

void fdWriteChars(int fd, const array<char>* cs) {
  writeOrMark(fd, cs->data, cs->size);
}

void fdWriteBytes(int fd, const array<unsigned char>* bs) {
  writeOrMark(fd, reinterpret_cast<const char*>(bs->data), bs->size);
}

/***********
 * bind to basic compress/decompress logic in zlib
 *   (the extra bit of logic here is to compress the original array length into the compressed output)
 ***********/
uint8_t compressLength(size_t len, uint8_t slen[9]) {
  // can we fit this length in one byte?
  if (len <= 0x3f) {
    slen[0] = static_cast<uint8_t>(len << 2);
    return 1;
  }

  // can we fit this length in two bytes?
  if (len <= 0x3fff) {
    *reinterpret_cast<uint16_t*>(slen) = 1 | static_cast<uint16_t>(len << 2);
    return 2;
  }

  // can we fit this length in four bytes?
  if (len <= 0x3fffffff) {
    *reinterpret_cast<uint32_t*>(slen) = 2 | static_cast<uint32_t>(len << 2);
    return 4;
  }

  // too big, we'll fall back on expanding by a byte
  slen[0] = 3;
  *reinterpret_cast<uint64_t*>(&slen[1]) = len;
  return 9;
}

uint8_t uncompressLength(const uint8_t* data, size_t size, size_t* len) {
  *len = 0;
  if (size == 0) {
    return 0;
  }

  switch (*data & 3) {
  case 0:
    *len = *data >> 2;
    return 1;
  case 1: {
    if (size < sizeof(uint16_t)) {
      return 0;
    }
    uint16_t encoded = 0;
    memcpy(&encoded, data, sizeof(encoded));
    *len = encoded >> 2;
    return 2;
  }
  case 2: {
    if (size < sizeof(uint32_t)) {
      return 0;
    }
    uint32_t encoded = 0;
    memcpy(&encoded, data, sizeof(encoded));
    *len = encoded >> 2;
    return 4;
  }
  default: {
    if (size < 1 + sizeof(uint64_t)) {
      return 0;
    }
    uint64_t encoded = 0;
    memcpy(&encoded, data + 1, sizeof(encoded));
    if constexpr (sizeof(size_t) < sizeof(uint64_t)) {
      if (encoded > static_cast<uint64_t>(std::numeric_limits<size_t>::max())) {
        return 0;
      }
    }
    *len = static_cast<size_t>(encoded);
    return 9;
  }
  }
}

size_t crossZLibCompressBound(size_t t) {
  // zlib's "compressBound" function isn't available in some versions
  return static_cast<size_t>(ceil(static_cast<double>(t) * 1.001)) + 12;
}

const array<uint8_t>* compressBytes(const array<uint8_t>* bs) {
  uint8_t slen[9];
  uint8_t slensz = compressLength(bs->size, slen);

  array<uint8_t>* r = makeArray<uint8_t>(slensz + crossZLibCompressBound(bs->size));
  memcpy(r->data, slen, slensz);

  size_t rlen = r->size - slensz;
  if (compress2(&r->data[slensz], reinterpret_cast<uLongf*>(&rlen), bs->data, static_cast<uLongf>(bs->size), Z_BEST_COMPRESSION) == Z_OK) {
    r->size = slensz + rlen;
  } else {
    r->size = 0;
  }
  return r;
}

const array<uint8_t>* uncompressBytes(const array<uint8_t>* bs) {
  if (bs == nullptr || bs->size == 0) {
    return makeArray<uint8_t>(0);
  }

  const size_t sourceLength = bs->size;
  size_t  ulen;
  uint8_t ulensz = uncompressLength(bs->data, sourceLength, &ulen);

  if (ulensz == 0 || sourceLength < ulensz ||
      sourceLength > static_cast<size_t>(std::numeric_limits<uLong>::max()) ||
      ulen > maxDecompressBytes() ||
      ulen > static_cast<size_t>(std::numeric_limits<long>::max())) {
    // (the last test matters only with the limit raised past LONG_MAX: a
    // length makeArray would see as negative gets the same empty result)
    return makeArray<uint8_t>(0);
  }

  array<uint8_t>* r = makeArray<uint8_t>(ulen);
  uLongf outputLength = static_cast<uLongf>(ulen);
  if (uncompress(r->data, &outputLength, bs->data + ulensz, sourceLength - ulensz) != Z_OK) {
    r->size = 0;
  } else {
    r->size = static_cast<size_t>(outputLength);
  }
  return r;
}

void runEvery(timespanT dt, bool (*pf)()) {
  addTimer(pf, dt.value/1000);
}

// bindings for all std::vectors
//  (a vector is read as its bytes, so its length in elements is its length in bytes over the size of an element)
size_t      vectorSize(const std::vector<uint8_t>& xs, size_t esize) { return esize == 0 ? 0 : xs.size()/esize; }
const char* vectorData(const std::vector<uint8_t>& xs) { return reinterpret_cast<const char*>(xs.data()); }

// where element i of a vector is, which is compared here with the number of
// elements the vector has: the Array instance for a vector (boot/amapping.hob)
// reads through this and nothing else
const char* vectorElement(const std::vector<uint8_t>& xs, size_t esize, long i) {
  const size_t n = vectorSize(xs, esize);
  if (i < 0 || static_cast<size_t>(i) >= n) {
    std::ostringstream ss;
    ss << "Array index out of range: " << i << " in a vector of length " << n;
    throw std::runtime_error(ss.str());
  }
  return reinterpret_cast<const char*>(xs.data()) + static_cast<size_t>(i) * esize;
}

// where the capture groups of a regex are, in a string that matched it: the
// second of two passes (lang/pat/regex.C says what they are, and regex.H how
// the table 't' is laid out). The first pass went backward over the string
// and left, for each position, the character tests of the regex that can be
// taken there and still reach its end at the end of the string.
//
// The regex is walked forward from its start. At each position the tests that
// can be reached without consuming a character are tried in the order a
// backtracking matcher would try them (depth first, the preferred side of
// each branch first, nothing twice at one position, so a loop that matches
// nothing is not gone around again), and the first that the backward pass
// left for the position is taken. The positions written on the way to a test
// that was not taken are put back, so what is left at the end is what was
// written on the path that matched.
//
// The result is a begin and an end for each group, in the order of the
// regex's group names, and 0 for both where a group was not on the path.
//
// 'at(i)' says whether anything can be taken at position i (or the regex
// ended, at the last), and after it 'viable(pc)' whether the test at pc can.
template <typename At, typename Viable>
static const array<long>* walkRegexCaptures(const array<int>* t, long n, const At& at, const Viable& viable) {
  const int*   td      = t->data;
  const int    slots   = td[CaptureTableSlots];
  const size_t instrs  = static_cast<size_t>(td[CaptureTableInstrs]);
  const int*   program = td + td[CaptureTableProgram];

  array<long>* spans = makeArray<long>(slots);
  for (int s = 0; s < slots; ++s) {
    spans->data[s] = 0;
  }

  // (what the walk keeps is kept from one call to the next, so that a call
  // allocates nothing but its result; none of it means anything between calls)
  struct Step {
    int  pc;   // the instruction to go to, or -1 to put a slot back
    int  slot;
    long was;
  };
  static thread_local std::vector<long> visited;
  static thread_local std::vector<Step> todo;
  visited.assign(instrs, 0);

  int pc = td[CaptureTableEntry];
  for (long i = 0; i <= n; ++i) {
    if (!at(i)) {
      break;
    }

    int  taken = -1;
    bool done  = false;

    todo.clear();
    todo.push_back(Step{pc, 0, 0});
    while (!todo.empty() && taken < 0 && !done) {
      const Step step = todo.back();
      todo.pop_back();

      if (step.pc < 0) {
        spans->data[step.slot] = step.was;
        continue;
      }
      if (visited[step.pc] == i + 1) {
        continue;
      }
      visited[step.pc] = i + 1;

      const int* instr = program + (3 * step.pc);
      switch (instr[0]) {
      case CaptureMatch:
        done = (i == n);
        break;
      case CaptureChar:
        if (viable(step.pc)) {
          taken = instr[1];
        }
        break;
      case CaptureSplit:
        todo.push_back(Step{instr[2], 0, 0});
        todo.push_back(Step{instr[1], 0, 0});
        break;
      case CaptureSave:
        todo.push_back(Step{-1, instr[1], spans->data[instr[1]]});
        spans->data[instr[1]] = i;
        todo.push_back(Step{instr[2], 0, 0});
        break;
      default:
        break;
      }
    }

    if (taken < 0) {
      break;
    }
    pc = taken;
  }
  return spans;
}

// ... where the backward pass was regexCaptureTrace's, through a DFA of the
// regex reversed: 'trace' is the state at each position, and a state lists
// the tests that can be taken where it was recorded
static const array<long>* regexCaptureSpans(const array<int>* t, const array<int>* trace) {
  const int* td      = t->data;
  const int* liveOff = td + td[CaptureTableLiveOffsets];
  const int* live    = td + td[CaptureTableLive];

  static thread_local std::vector<long> viable;
  viable.assign(static_cast<size_t>(td[CaptureTableInstrs]), 0);

  long now = 0;
  return walkRegexCaptures(
    t, trace->size - 1,
    [&](long i) {
      const int state = trace->data[i];
      if (state < 0) {
        return false;
      }
      now = i + 1;
      for (int k = liveOff[state]; k < liveOff[state + 1]; ++k) {
        viable[live[k]] = now;
      }
      return true;
    },
    [&](int pc) { return viable[pc] == now; }
  );
}

// ... and where the regex has no such DFA (it would have been too large), so
// the backward pass is made here, over the string's characters: the tests
// that can be taken at a position are those that take its character and can
// come right before one that can be taken at the next, or before the end of
// the regex at the end of the string. Each position's set is kept, a bit for
// each test.
static const array<long>* regexCaptureSpansOf(const array<int>* t, const array<char>* cs) {
  const int*   td        = t->data;
  const size_t tests     = static_cast<size_t>(td[CaptureTableChars]);
  const size_t words     = (tests + 31) / 32;
  const int*   charIndex = td + td[CaptureTableCharIndex];
  const int*   preds     = td + td[CaptureTablePreds];
  const int*   byteSets  = td + td[CaptureTableByteSets];
  const long   n         = cs->size;

  static thread_local std::vector<uint32_t> sets;
  static thread_local std::vector<uint32_t> before;
  sets.assign(static_cast<size_t>(n + 1) * words, 0);
  before.resize(words);

  for (long i = n - 1; i >= 0; --i) {
    // the tests that can come before what can be taken at i+1
    if (i + 1 == n) {
      for (size_t w = 0; w < words; ++w) {
        before[w] = static_cast<uint32_t>(preds[(tests * words) + w]);
      }
    } else {
      std::fill(before.begin(), before.end(), 0);
      const uint32_t* next = &sets[static_cast<size_t>(i + 1) * words];
      for (size_t w = 0; w < words; ++w) {
        for (uint32_t bits = next[w]; bits != 0; bits &= bits - 1) {
          const int* p = preds + (((w * 32) + static_cast<size_t>(__builtin_ctz(bits))) * words);
          for (size_t v = 0; v < words; ++v) {
            before[v] |= static_cast<uint32_t>(p[v]);
          }
        }
      }
    }

    // ... that take the character at i
    const int* takes = byteSets + (static_cast<size_t>(static_cast<uint8_t>(cs->data[i])) * words);
    uint32_t*  here  = &sets[static_cast<size_t>(i) * words];
    uint32_t   any   = 0;
    for (size_t w = 0; w < words; ++w) {
      here[w] = before[w] & static_cast<uint32_t>(takes[w]);
      any    |= here[w];
    }
    if (any == 0) {
      // nothing from here back can be part of a match
      break;
    }
  }

  const uint32_t* here = nullptr;
  const array<long>* spans = walkRegexCaptures(
    t, n,
    [&](long i) {
      here = &sets[static_cast<size_t>(i) * words];
      return true;
    },
    [&](int pc) {
      const size_t k = static_cast<size_t>(charIndex[pc]);
      return (here[k / 32] & (static_cast<uint32_t>(1) << (k % 32))) != 0;
    }
  );

  // (a long string's sets are not held on to)
  if (sets.capacity() > (static_cast<size_t>(1) << 20)) {
    std::vector<uint32_t>().swap(sets);
  }
  return spans;
}

void initStdFuncDefs(cc& ctx) {
  ctx.bind("regexCaptureSpans",     &regexCaptureSpans);
  ctx.bind("regexCaptureSpansOf",   &regexCaptureSpansOf);
  ctx.bind("malloc",                &memalloc);
  ctx.bind("mallocz",               &memallocz);
  ctx.bind("printMemoryPool",       &printMemoryPool);
  ctx.bind("getMemoryPool",         &getMemoryPool);
  ctx.bind("unsafeSetRegion",       &setThreadRegion);
  ctx.bind("unsafeMakeMemRegion",   &makeMemRegion);
  ctx.bind("unsafeClearMemoryPool", &clearMemoryPool);
  ctx.bind("unsafeAbortAtMemUsage", &abortAtMemUsage);

  ctx.bind("showChar",     &showChar);
  ctx.bind("showByte",     &showByte);
  ctx.bind("showByteV",    &showByteV);
  ctx.bind("showShort",    &showShort);
  ctx.bind("showInt",      &showInt);
  ctx.bind("showLong",     &showLong);
  ctx.bind("showInt128",   &showInt128);
  ctx.bind("showFloat",    &showFloat);
  ctx.bind("showDouble",   &showDouble);
  ctx.bind("showString",   &showString);
  ctx.bind("hobbesStringLiteral", &hobbesStringLiteral);
  ctx.bind("showTimespan", &showTimespanV);
  ctx.bind("showTime",     &showTimeV);
  ctx.bind("showDateTime", &showDateTimeV);
  ctx.bind("strftime",     &formatTimeV);
  ctx.bind("strfdatetime", &formatDateTime);
  ctx.bind("now",          &now);
  ctx.bind("date",         &truncDate);
  ctx.bind("time",         &truncTime);
  ctx.bind("datetimeAt",   &datetimeAt);
  ctx.bind("gmtoffset",    &gmtoffset);
  ctx.bind("localtime",    &hlocaltime);
  ctx.bind("gmtime",       &hgmtime);

  ctx.bind("captureStdout", &captureStdout);
  ctx.bind("putStr",        &putStr);
  ctx.bind("releaseStdout", &releaseStdout);

  ctx.bind("readChar",   &readChar);
  ctx.bind("readByte",   &readByte);
  ctx.bind("readShort",  &readShort);
  ctx.bind("readInt",    &readInt);
  ctx.bind("readLong",   &readLong);
  ctx.bind("readInt128", static_cast<const maybe<int128_t>::ty*(*)(const array<char>*)>(&readInt128));
  ctx.bind("readFloat",  &readFloat);
  ctx.bind("readDouble", &readDouble);

  // std::string* assignment (dangerous and hidden!)
  ctx.bind("stdstringAssign", &stdstringAssign);

  // a source of randomness (maybe worth revisiting!)
  srand(::time(nullptr));
  ctx.bind("random", &random);
  ctx.bind("lrand",  &lrand);
  ctx.bind("ceil",   &lceil);
  ctx.bind("floor",  &lfloor);
  ctx.bind("truncd", &truncd);
  ctx.bind("sqrt",   &dsqrt);
  ctx.bind("log",    &dlog);
  ctx.bind("abs",    &dfabs);

  // this should never be called, it's only here to do something in the event of variant tag match failure
  ctx.bind(".failvarmatch", &failvarmatch);

  // where an array index that is outside its array goes
  ctx.bind(".failArrayIndex", &failArrayIndex);
  ctx.bind(".failArrayCount", &failArrayCount);

  // how a penum is shown
  ctx.bind(".penumLabel", &penumLabel);

  // where a division or a shift that has no result goes
  ctx.bind(".failDivideByZero", &failDivideByZero);
  ctx.bind(".failDivideOverflow", &failDivideOverflow);
  ctx.bind(".failShiftDistance", &failShiftDistance);

  // called where code refers to a global variable whose definition failed after that code was compiled
  ctx.bind(".failglobalref", &failglobalref);

  // bounds the length newArray was handed before it becomes an allocation
  ctx.bind(".checkedArrayByteSize", &checkedArrayByteSize);
  // ... and the summed length two arrays being concatenated would have
  ctx.bind(".checkedArrayConcatByteSize", &checkedArrayConcatByteSize);

  // what bvLength calls for a bit vector whose first byte is out of step with the bytes after it
  ctx.bind("invalidBitvec", &invalidBitvec);

  // string comparisons
  ctx.bind("cstrlen", &cstrlen);
  ctx.bind("cstrelem", &cstrelem);
  ctx.bind("cptrelem", &cptrelem);

  // dump some bytes
  ctx.bind(".dumpBytes", &dumpBytes);

  // block codecs for primitives (maybe just emit reasonable code for these?)
  ctx.bind("fdReadBool",    &fdRead<bool>);
  ctx.bindExternFunction("fdWriteBool", lift<void(int, bool)>::type(ctx), rcast<void*>(&fdWriteBool));
  ctx.bind("fdReadByte",    &fdRead<unsigned char>);
  ctx.bind("fdWriteByte",   &fdWrite<unsigned char>);
  ctx.bind("fdReadChar",    &fdRead<char>);
  ctx.bind("fdWriteChar",   &fdWrite<char>);
  ctx.bind("fdReadShort",   &fdRead<short>);
  ctx.bind("fdWriteShort",  &fdWrite<short>);
  ctx.bind("fdReadInt",     &fdRead<int>);
  ctx.bind("fdWriteInt",    &fdWrite<int>);
  ctx.bind("fdReadLong",    &fdRead<long>);
  ctx.bind("fdWriteLong",   &fdWrite<long>);
  ctx.bind("fdReadBlockLen", &fdReadBlockLen);
  ctx.bind("fdReadBlockLenOf", &fdReadBlockLenOf);
  ctx.bind("fdRejectBlockTag", &fdRejectBlockTag);
  ctx.bind("fdReadInt128",  &fdRead<int128_t>);
  ctx.bind("fdWriteInt128", &fdWrite<int128_t>);
  ctx.bind("fdReadFloat",   &fdRead<float>);
  ctx.bind("fdWriteFloat",  &fdWrite<float>);
  ctx.bind("fdReadDouble",  &fdRead<double>);
  ctx.bind("fdWriteDouble", &fdWrite<double>);

  ctx.bind("fdWriteChars", &fdWriteChars);
  ctx.bind("fdWriteBytes", &fdWriteBytes);

  // support basic zlib compression on byte arrays (why not?  we're already linking it in)
  ctx.bind("compress",   &compressBytes);
  ctx.bind("decompress", &uncompressBytes);

  ctx.bind("runEvery", &runEvery);

  ctx.bind("vectorSize", &vectorSize);
  ctx.bind("vectorData", &vectorData);
  ctx.bind("vectorElement", &vectorElement);
}

}

