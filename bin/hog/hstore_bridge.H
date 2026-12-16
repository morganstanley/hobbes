/*
 * hstore_bridge : the raw C++ sinks that hog's JIT-compiled transaction
 * readers (bin/hog/boot/read.hob) call by name via session.C's
 * loggerCompiler(). Pulled out of session.C so that a fuzz harness can bind
 * the exact same functions without linking Session/StoredSeries state.
 */

#ifndef HOG_HSTORE_BRIDGE_H_INCLUDED
#define HOG_HSTORE_BRIDGE_H_INCLUDED

#include <hobbes/storage.H>

#include <cstddef>
#include <cstdint>

namespace hog {

// n/bytes/asIfLen arrive here as the raw bits of a signed Hobbes 'long' read
// straight off the wire (bin/hog/boot/read.hob) -- taking them as 'long'
// rather than 'size_t' (both lift to the same Hobbes type, so this changes
// no call site's type) lets each function reject a negative count itself
// before it is ever converted to the size_t that storage::Transaction and
// makeArray use, instead of letting it wrap into a huge unsigned value
// (STRFR-433920).
bool hstoreCanRead(hobbes::storage::Transaction& txn, long n);

// Can 'n' values that take 'size' bytes of memory each be made, out of what is
// left in this transaction? Asked before the memory for them is allocated (and
// cleared). The answer is no
//  * if there aren't as many bytes left as values of that size must have (see
//    maxMemoryFor), or
//  * if the thread's memory pool would go past the limit set by DecodeLimit.
//    The pool is cleared after each statement, so that is what one statement uses
// (An answer, not an exception, as that can't be relied on to leave compiled
// code: it never can on macOS, and some versions of libgcc lose track too.)
bool hstoreCanMake(hobbes::storage::Transaction& txn, long n, long size);

// limits the memory that this thread reads a statement's values into while this
// is in scope (otherwise hstoreCanMake only refuses what isn't a size: the types
// of a session on this host aren't held to checkWireType either)
class DecodeLimit {
public:
  explicit DecodeLimit(uint64_t maxBytes);
  ~DecodeLimit();
  DecodeLimit(const DecodeLimit&) = delete;
  DecodeLimit& operator=(const DecodeLimit&) = delete;
private:
  uint64_t before;
};

const uint8_t* hstoreUnsafeRead(hobbes::storage::Transaction& txn, long n);
const uint8_t* hstoreUnsafeReadFixedArray(hobbes::storage::Transaction& txn, long bytes, long asIfLen);

}

#endif
