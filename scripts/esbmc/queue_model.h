// What ESBMC needs around the 'writer' and 'reader' that check-queue.py takes
// out of hobbes/storage.H: shared words, and a futex that reports a lost
// wake-up. Everything here stands in for the real thing; see README.md.
#include <cstddef>
#include <cstdint>

extern "C" {
unsigned nondet_uint();
long     nondet_long();
void __ESBMC_assume(bool);
void __ESBMC_assert(bool, const char*);
void __ESBMC_atomic_begin();
void __ESBMC_atomic_end();
}

// only as much of these as the code names
namespace std {
struct string { string() {} string(const char*) {} };
inline string operator+(const string&, const string&) { return string(); }
inline string to_string(size_t) { return string(); }
struct runtime_error { runtime_error(const string&) {} };
template <typename A, typename B> struct pair { A first; B second; pair(A a, B b) : first(a), second(b) {} };
template <typename F> struct function { function() {} template <typename G> function(G) {} void operator()() const {} };
}
namespace internal { namespace spin { inline long poll_tickNS() { return nondet_long(); } } }

#define PRIV_HSTORE_LIKELY(x)   (x)
#define PRIV_HSTORE_UNLIKELY(x) (x)

// the two exchanges, as single steps of sequentially consistent memory
static void uxchg(volatile uint32_t* p, uint32_t x) { *p = x; }
static uint32_t xchg(volatile uint32_t* p, uint32_t x) {
  __ESBMC_atomic_begin();
  const uint32_t o = *p;
  *p = x;
  __ESBMC_atomic_end();
  return o;
}
static unsigned spin(unsigned) { return nondet_uint(); }

// Each side says when it has done all of its work. After that, nobody is left
// to wake the other.
static bool asleep = false, writerDone = false, readerDone = false;

using WaitFn = void (*)(volatile uint32_t*, int, size_t, const std::function<void()>&);
using WakeFn = void (*)(volatile uint32_t*, int);

// FUTEX_WAIT: sleep if the word still has the value that was seen in it
static void modelWait(volatile uint32_t* p, int v, size_t, const std::function<void()>&) {
  __ESBMC_atomic_begin();
  const bool sleeps = *p == static_cast<uint32_t>(v);
  if (sleeps) {
    const bool otherDone = (v == PRIV_HSTORE_STATE_READER_WAITING) ? writerDone : readerDone;
    __ESBMC_assert(!asleep, "both sides are asleep");
    __ESBMC_assert(!otherDone, "asleep with nobody left to wake it");
    asleep = true;
  }
  __ESBMC_atomic_end();
  if (sleeps) {
    __ESBMC_assume(!asleep);
  }
}
static void modelWake(volatile uint32_t*, int) { asleep = false; }
