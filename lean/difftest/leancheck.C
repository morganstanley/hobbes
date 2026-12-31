/*
 * leancheck: see leancheck.H.
 *
 * The Lean runtime is started as its manual says a program that is not
 * written in Lean has to start it ("Initialization" under the foreign
 * function interface, and src/lake/examples/reverse-ffi in the Lean
 * sources): lean_initialize_runtime_module, then the initializer of the
 * library's root module, which runs those of the modules it imports, then
 * lean_io_mark_end_initialization. A thread the runtime did not start has to
 * tell it so before it calls Lean code (lean_initialize_thread) and when it
 * ends (lean_finalize_thread).
 */
#include "leancheck.H"

#include <stdexcept>

#ifdef HOBBES_LEAN_CHECK

#include <lean/lean.h>
#include <mutex>
#include <thread>

extern "C" {
void         lean_initialize_runtime_module();
void         lean_io_mark_end_initialization();
void         lean_initialize_thread();
void         lean_finalize_thread();
lean_object* initialize_HobbesCheck(uint8_t builtin, lean_object* w);
// HobbesCheck.hobbesLeanCheck : String → String (an exported function owns
// its argument and hands back a result its caller owns)
lean_object* hobbes_lean_check(lean_object* line);
}

namespace hobbes_lean {
namespace {

std::mutex& lock() {
  static std::mutex m;
  return m;
}

// started once, by the first thread that asks
struct Runtime {
  std::thread::id starter;
  Runtime() : starter(std::this_thread::get_id()) {
    lean_initialize_runtime_module();
    // (1: as for a program written in Lean)
    lean_object* r = initialize_HobbesCheck(1, lean_io_mk_world());
    if (!lean_io_result_is_ok(r)) {
      lean_io_result_show_error(r);
      lean_dec(r);
      throw std::runtime_error("the Lean library of the model's type check did not start");
    }
    lean_dec_ref(r);
    lean_io_mark_end_initialization();
  }
};

// every other thread that calls the library
struct Thread {
  bool told = false;
  void tell(const Runtime& rt) {
    if (!told && std::this_thread::get_id() != rt.starter) {
      lean_initialize_thread();
      told = true;
    }
  }
  ~Thread() {
    if (told) {
      lean_finalize_thread();
    }
  }
};

} // namespace

bool leanCheckLinked() {
  return true;
}

std::string leanCheck(const std::string& line) {
  std::lock_guard<std::mutex> hold(lock());
  static Runtime              rt;
  static thread_local Thread  th;
  th.tell(rt);

  lean_object* r = hobbes_lean_check(lean_mk_string_from_bytes(line.data(), line.size()));
  std::string  verdict(lean_string_cstr(r), lean_string_size(r) - 1);
  lean_dec(r);
  return verdict;
}

} // namespace hobbes_lean

#else

namespace hobbes_lean {

bool leanCheckLinked() {
  return false;
}

std::string leanCheck(const std::string&) {
  return "malformed this program was built without the model's type check (HOBBES_LEAN_CHECK)";
}

} // namespace hobbes_lean

#endif
