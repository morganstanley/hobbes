// LD_PRELOAD: on std::terminate, show how far the unwinder gets and what it knows about each pc
#include <cstdio>
#include <cstdlib>
#include <exception>
#include <unwind.h>
#include <dlfcn.h>
#include <unistd.h>
#include <fcntl.h>
struct dwarf_eh_bases { void* tbase; void* dbase; void* func; };
extern "C" const void* _Unwind_Find_FDE(void*, dwarf_eh_bases*);
static _Unwind_Reason_Code cb(_Unwind_Context* c, void*) {
  int before = 0;
  void* ip = (void*)_Unwind_GetIPInfo(c, &before);
  void* cfa = (void*)_Unwind_GetCFA(c);
  Dl_info di; const char* sym = "?"; const char* obj = "?";
  if (dladdr(ip, &di)) { if (di.dli_sname) sym = di.dli_sname; if (di.dli_fname) obj = di.dli_fname; }
  dwarf_eh_bases b{};
  const void* fde = _Unwind_Find_FDE((char*)ip - 1, &b);
  fprintf(stderr, "  ip=%p cfa=%p fde=%p func=%p %s (%s)\n", ip, cfa, fde, b.func, sym, obj);
  return _URC_NO_REASON;
}
static void hook() {
  fprintf(stderr, "=== terminate hook: unwinder's view of the stack ===\n");
  _Unwind_Backtrace(cb, nullptr);
  fprintf(stderr, "=== /proc/self/maps ===\n");
  int fd = open("/proc/self/maps", O_RDONLY); char buf[65536]; ssize_t n;
  while ((n = read(fd, buf, sizeof buf)) > 0) (void)!write(2, buf, n);
  abort();
}
__attribute__((constructor)) static void init() { std::set_terminate(hook); }
