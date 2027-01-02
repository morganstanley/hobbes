// A producer puts VALUES values in a queue with room for COUNT - 1, and a
// reader in another thread takes them out. Each value must arrive, once and
// in order, and neither side may be left asleep.
#include "queue_extracted.h"
#include <pthread.h>

// With FINISHES, the check is of itself: it must fail, which shows that the
// limits it runs under are enough for both sides to get to the end.
#if defined(FINISHES)
#define AT_THE_END(otherDone) __ESBMC_assert(!(otherDone), "both sides finish")
#else
#define AT_THE_END(otherDone)
#endif

static volatile uint32_t state, readIndex, writeIndex;
static uint8_t           data[COUNT];

static pqueue_config queue() {
  pqueue_config c;
  c.valuesz     = 1;
  c.count       = COUNT;
  c.wstate      = &state;
  c.readerIndex = &readIndex;
  c.writerIndex = &writeIndex;
  c.data        = data;
  return c;
}

static void* consume(void*) {
  reader r(queue());
  std::function<void()> noTimeout;
  for (uint32_t i = 0; i < VALUES; ++i) {
    const uint8_t* p = r.next(0, noTimeout);
    __ESBMC_assert(*p == i + 1, "a value was lost, overwritten or out of order");
    r.pop();
  }
  __ESBMC_atomic_begin();
  readerDone = true;
  __ESBMC_assert(!asleep, "the writer was left asleep");
  AT_THE_END(writerDone);
  __ESBMC_atomic_end();
  return nullptr;
}

int main() {
  writer w(queue());
  pthread_t t;
  pthread_create(&t, nullptr, consume, nullptr);
  for (uint32_t i = 0; i < VALUES; ++i) {
    uint8_t* p = w.next();
    *p = static_cast<uint8_t>(i + 1);
    w.push();
  }
  __ESBMC_atomic_begin();
  writerDone = true;
  __ESBMC_assert(!asleep, "the reader was left asleep");
  AT_THE_END(readerDone);
  __ESBMC_atomic_end();
  return 0;
}
