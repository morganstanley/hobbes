/*
 * storeerrors : hold errors made while compiled code stores a value, until that code has returned
 */

#ifndef HOBBES_DB_STOREERRORS_H_INCLUDED
#define HOBBES_DB_STOREERRORS_H_INCLUDED

#include <cstddef>
#include <cstdint>
#include <exception>
#include <memory>
#include <vector>

namespace hobbes {

// Storing a value runs compiled code, which calls back into C++ to allocate
// and map parts of the file, and any of that can fail (the disk is full, say).
// An exception can't be relied on to get out through compiled code: depending
// on the unwinder that the process has, it ends the process instead.
//
// So whoever calls compiled code that stores a value does it like this:
//
//    StoreErrors errors;
//    compiledStoreFn(...);
//    errors.rethrow();
//
// While one of these is in scope on a thread, the functions that compiled code
// calls to store a value keep their error here and return something that the
// compiled code can go on with, up to its end. The value is then incomplete, so
// what calls this must not count it as stored.
//
// (Without one in scope, those functions throw as they always did.)
//
// This covers errors with the file, and values that can't be represented. It
// doesn't cover a failure to allocate memory.
class StoreErrors {
public:
  StoreErrors();
  ~StoreErrors();
  StoreErrors(const StoreErrors&) = delete;
  StoreErrors& operator=(const StoreErrors&) = delete;

  // throw the error that was kept, if there is one
  void rethrow();

  // the innermost of these in scope on this thread, or null
  static StoreErrors* current();

  bool failed() const { return static_cast<bool>(this->error); }

  // keep the exception being handled (the first one is the one that matters)
  void keep();

  // The array that was allocated last: compiled code maps an array right after
  // it has allocated it. If either fails then it is given memory of the same
  // size to write into, which is gone when this goes out of scope.
  void  allocated(uint64_t ref, size_t len, size_t bytes);
  bool  wasAllocated(uint64_t ref) const { return this->arrayBytes > 0 && this->arrayRef == ref; }
  char* standInArray();
  bool  isStandIn(const void*) const;
private:
  StoreErrors*                         outer;
  std::exception_ptr                   error;
  uint64_t                             arrayRef   = 0;
  size_t                               arrayLen   = 0;
  size_t                               arrayBytes = 0;
  std::vector<std::unique_ptr<char[]>> standIns;
};

// call 'f', for compiled code that is storing a value
// (once there has been an error nothing more is stored, so then this does nothing)
template <typename F>
  void keepingStoreErrors(F f) {
    StoreErrors* errors = StoreErrors::current();
    if (errors == nullptr) {
      f();
    } else if (!errors->failed()) {
      try {
        f();
      } catch (...) {
        errors->keep();
      }
    }
  }

}

#endif
