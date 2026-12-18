#include "hstore_bridge.H"

#include <hobbes/hobbes.H>

#include <cstring>
#include <limits>

#include "limits.H"

namespace hog {

using namespace hobbes;

bool hstoreCanRead(storage::Transaction& txn, long n) {
  // a negative count must never reach Transaction::canRead as a size_t: cast
  // here it would wrap to a huge value (STRFR-433920)
  return n >= 0 && txn.canRead(static_cast<size_t>(n));
}

static thread_local uint64_t decodeLimit = std::numeric_limits<uint64_t>::max();

DecodeLimit::DecodeLimit(uint64_t maxBytes) : before(decodeLimit) { decodeLimit = maxBytes; }
DecodeLimit::~DecodeLimit() { decodeLimit = this->before; }

bool hstoreCanMake(storage::Transaction& txn, long n, long size) {
  if (n < 0 || size < 0) {
    return false;
  }
  if (decodeLimit == std::numeric_limits<uint64_t>::max()) {
    return true;
  }
  const auto count = static_cast<uint64_t>(n), each = static_cast<uint64_t>(size);

  // (rounded down, so that this only refuses what certainly isn't there)
  const uint64_t least = each > maxMemoryPastWire ? (each - maxMemoryPastWire) / maxMemoryPerWireByte : 0;
  uint64_t wire = 0, bytes = 0;
  if (__builtin_mul_overflow(count, least, &wire) || wire > static_cast<uint64_t>(std::numeric_limits<long>::max()) || !hstoreCanRead(txn, static_cast<long>(wire)) || __builtin_mul_overflow(count, each, &bytes)) {
    return false;
  }
  const uint64_t used = threadRegion().used();
  return used <= decodeLimit && bytes <= decodeLimit - used;
}

const uint8_t* hstoreUnsafeRead(storage::Transaction& txn, long n) {
  if (n < 0) {
    throw std::runtime_error("hstoreUnsafeRead: negative count");
  }
  const auto *p = txn.ptr();
  txn.skip(static_cast<size_t>(n));
  return p;
}

const uint8_t* hstoreUnsafeReadFixedArray(storage::Transaction& txn, long bytes, long asIfLen) {
  if (bytes < 0 || asIfLen < 0) {
    throw std::runtime_error("hstoreUnsafeReadFixedArray: negative length");
  }
  array<uint8_t>* result = makeArray<uint8_t>(bytes);
  result->size = asIfLen;

  memcpy(result->data, txn.ptr(), bytes);
  txn.skip(static_cast<size_t>(bytes));
  return reinterpret_cast<const uint8_t*>(result);
}

}
