// LD_PRELOAD: for each throw of the "Corrupt compressed series model" error, show the unwinder's view of the stack
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <stdexcept>
#include <typeinfo>
#include <unwind.h>
#include <dlfcn.h>
struct dwarf_eh_bases { void* tbase; void* dbase; void* func; };
extern "C" const void* _Unwind_Find_FDE(void*, dwarf_eh_bases*);
static _Unwind_Reason_Code cb(_Unwind_Context* c, void*) {
  int before = 0;
  void* ip = (void*)_Unwind_GetIPInfo(c, &before);
  Dl_info di; const char* sym = "?"; const char* obj = "JIT?";
  if (dladdr(ip, &di)) { if (di.dli_sname) sym = di.dli_sname; if (di.dli_fname) obj = strrchr(di.dli_fname,'/') ? strrchr(di.dli_fname,'/')+1 : di.dli_fname; }
  dwarf_eh_bases b{};
  const void* fde = _Unwind_Find_FDE((char*)ip - 1, &b);
  fprintf(stderr, "  ip=%p cfa=%p fde=%p func=%p %.90s (%s)\n", ip, (void*)_Unwind_GetCFA(c), fde, b.func, sym, obj);
  return _URC_NO_REASON;
}
extern "C" void __cxa_throw(void* obj, std::type_info* ti, void (*dtor)(void*)) {
  static auto real = (void (*)(void*, std::type_info*, void (*)(void*)))dlsym(RTLD_NEXT, "__cxa_throw");
  if (ti && *ti == typeid(std::runtime_error)) {
    const char* w = static_cast<std::runtime_error*>(obj)->what();
    if (strstr(w, "Corrupt compressed series model")) {
      fprintf(stderr, "=== throw: %s ===\n", w);
      _Unwind_Backtrace(cb, nullptr);
      fprintf(stderr, "=== end ===\n");
    }
  }
  real(obj, ti, dtor);
  __builtin_unreachable();
}
