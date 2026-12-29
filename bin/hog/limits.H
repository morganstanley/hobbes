#ifndef HOG_LIMITS_H_INCLUDED
#define HOG_LIMITS_H_INCLUDED

#include <cstdint>
#include <stdexcept>
#include <string>

namespace hog {

// The largest compressed frame or inflated segment accepted by batchrecv.
// This stays bounded because both forms are held in memory while a batch is
// validated, and the inflated data is also copied into a transaction buffer.
constexpr uint64_t defaultMaxSegmentBytes = 1ull * 1024 * 1024 * 1024;

// The largest group name accepted by batchrecv. It is used as one component of a
// path, which file systems commonly limit to 255 bytes, so this refuses nothing
// that could have been stored.
constexpr uint64_t maxGroupNameBytes = 4096;

// The most that the types declared by one network session may cost to prepare
// for, in the units of typecost.H: very roughly a minute of compiling, and
// some 1,500 statements storing records of eight fields (or 600 in a compressed
// session, which has models of them as well).
constexpr uint64_t defaultMaxSessionCost = 20000;

// The most memory that the values of one statement may be read into, for a
// receiver with the given segment limit. A value can be much larger in memory
// than it is in a transaction, because a variant takes the size of its largest
// constructor whichever one was sent. What is used while reading counts too: in
// all some 3 to 7 times what was sent for arrays of strings and records, and up
// to 25 or so for arrays of optional values that are mostly absent. (The least of
// this is room for a statement of 10MB of those, about what a sender puts in a
// segment, where the segment limit has been set low.)
constexpr uint64_t maxDecodedBytes(uint64_t maxSegmentBytes) {
  constexpr uint64_t least = 256ull * 1024 * 1024;
  return maxSegmentBytes < least ? least : maxSegmentBytes;
}

// The most memory that a value may take which has 'wire' bytes in a transaction:
// no statement can have a type with a value that takes more (checkWireType in
// session.H), so a reader that is about to make one can tell that its bytes
// aren't there before it makes it. Padding and tags are within the factor, and
// the rest is for variants with one large constructor.
constexpr uint64_t maxMemoryPerWireByte = 16;
constexpr uint64_t maxMemoryPastWire    = 64 * 1024;
constexpr uint64_t maxMemoryFor(uint64_t wire) {
  return wire * maxMemoryPerWireByte + maxMemoryPastWire;
}

class InflatedByteCounter {
public:
  explicit InflatedByteCounter(uint64_t maxBytes) : totalBytes(0), maxBytes(maxBytes) {}

  void add(uint64_t bytes) {
    // Subtract before comparing so an extreme runtime setting cannot make the
    // cumulative count wrap and bypass the limit.
    if (bytes > this->maxBytes - this->totalBytes) {
      throw std::runtime_error("gzip segment inflated past " + std::to_string(this->maxBytes) + " bytes");
    }
    this->totalBytes += bytes;
  }

private:
  uint64_t totalBytes;
  uint64_t maxBytes;
};

}

#endif
