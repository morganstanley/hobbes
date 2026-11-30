// LD_PRELOAD: log every __register_frame/__deregister_frame of hobbes-test with the pc range of the section
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <cstdint>
#include <cerrno>
#include <dlfcn.h>
#include <unistd.h>
#include <fcntl.h>
static int logfd = -1;
static uint64_t uleb(const uint8_t*& p) { uint64_t r = 0; int s = 0; uint8_t b; do { b = *p++; r |= uint64_t(b & 0x7f) << s; s += 7; } while (b & 0x80); return r; }
static unsigned encSize(uint8_t e) { switch (e & 0x0f) { case 0: case 4: case 0xc: return 8; case 2: case 0xa: return 2; case 3: case 0xb: return 4; default: return 0; } }
static uint64_t rd(const uint8_t*& p, uint8_t e, bool rel) {
  const uint8_t* at = p; int64_t v = 0;
  switch (e & 0x0f) {
  case 0: case 4: case 0xc: { int64_t x; memcpy(&x, p, 8); v = x; p += 8; break; }
  case 3: { uint32_t x; memcpy(&x, p, 4); v = x; p += 4; break; }
  case 0xb: { int32_t x; memcpy(&x, p, 4); v = x; p += 4; break; }
  case 2: { uint16_t x; memcpy(&x, p, 2); v = x; p += 2; break; }
  case 0xa: { int16_t x; memcpy(&x, p, 2); v = x; p += 2; break; }
  default: return 0;
  }
  if (rel && (e & 0x70) == 0x10) v += (int64_t)(uintptr_t)at;
  return (uint64_t)v;
}
static uint8_t fdeEnc(const uint8_t* cie) { // cie points at the length word
  const uint8_t* p = cie + 8; uint8_t ver = *p++;
  const char* aug = (const char*)p; p += strlen(aug) + 1;
  uleb(p); uleb(p); if (ver == 1) ++p; else uleb(p);
  if (aug[0] != 'z') return 0;
  uleb(p);
  for (const char* a = aug + 1; *a; ++a) {
    if (*a == 'R') return *p;
    else if (*a == 'P') { uint8_t e = *p++; p += encSize(e); }
    else if (*a == 'L') ++p;
  }
  return 0;
}
static void range(const void* begin, uint64_t& lo, uint64_t& hi, unsigned& n, uint64_t& bytes) {
  lo = ~0ULL; hi = 0; n = 0;
  const uint8_t* p = (const uint8_t*)begin;
  for (;;) {
    uint32_t len; memcpy(&len, p, 4);
    if (len == 0 || len == 0xffffffff) break;
    uint32_t id; memcpy(&id, p + 4, 4);
    if (id != 0) {
      const uint8_t* cie = p + 4 - id;
      uint8_t e = fdeEnc(cie);
      const uint8_t* q = p + 8;
      uint64_t b = rd(q, e, true), sz = rd(q, e & 0x0f, false);
      if (b < lo) lo = b;
      if (b + sz > hi) hi = b + sz;
      ++n;
    }
    p += 4 + len;
  }
  bytes = p - (const uint8_t*)begin;
}
static void note(char k, const void* begin) {
  if (logfd < 0) return;
  uint64_t lo, hi, bytes; unsigned n; range(begin, lo, hi, n, bytes);
  char buf[160]; int c = snprintf(buf, sizeof buf, "%c %d %p %llx %llx %u %llu\n", k, (int)getpid(), begin, (unsigned long long)lo, (unsigned long long)hi, n, (unsigned long long)bytes);
  (void)!write(logfd, buf, c);
}
extern "C" void __register_frame(void* b) {
  static auto real = (void (*)(void*))dlsym(RTLD_NEXT, "__register_frame");
  note('R', b); real(b);
}
extern "C" void __deregister_frame(void* b) {
  static auto real = (void (*)(void*))dlsym(RTLD_NEXT, "__deregister_frame");
  note('D', b); real(b);
}
__attribute__((constructor)) static void init() {
  const char* d = getenv("REGLOG_DIR");
  if (!d || strcmp(program_invocation_short_name, "hobbes-test") != 0) return;
  char path[512]; snprintf(path, sizeof path, "%s/reglog.%d", d, (int)getpid());
  logfd = open(path, O_WRONLY | O_CREAT | O_APPEND | O_CLOEXEC, 0644);
}
