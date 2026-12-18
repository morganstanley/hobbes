#include <hobbes/db/storeerrors.H>

#include <algorithm>
#include <cstring>

namespace hobbes {

static thread_local StoreErrors* currentStoreErrors = nullptr;

StoreErrors::StoreErrors() : outer(currentStoreErrors) {
  currentStoreErrors = this;
}

StoreErrors::~StoreErrors() {
  currentStoreErrors = this->outer;
}

StoreErrors* StoreErrors::current() {
  return currentStoreErrors;
}

void StoreErrors::rethrow() {
  if (this->error) {
    std::rethrow_exception(this->error);
  }
}

void StoreErrors::keep() {
  if (!this->error) {
    this->error = std::current_exception();
  }
}

void StoreErrors::allocated(uint64_t ref, size_t len, size_t bytes) {
  this->arrayRef   = ref;
  this->arrayLen   = len;
  this->arrayBytes = bytes;
}

char* StoreErrors::standInArray() {
  this->standIns.emplace_back(new char[this->arrayBytes]);
  char* p = this->standIns.back().get();
  memcpy(p, &this->arrayLen, sizeof(this->arrayLen)); // (as a stored array starts with its length)
  return p;
}

bool StoreErrors::isStandIn(const void* p) const {
  return std::any_of(this->standIns.begin(), this->standIns.end(), [p](const std::unique_ptr<char[]>& s) { return s.get() == p; });
}

}
