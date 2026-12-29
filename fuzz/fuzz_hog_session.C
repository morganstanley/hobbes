// Fuzz the hog collector's transaction deserializer: the JIT-compiled
// HStoreRead instances in bin/hog/boot/read.hob, which read untrusted
// length fields out of a storage::Transaction and feed them to
// hstoreUnsafeReadFixedArray / newArray (see STRFR-433920). This is a fourth
// untrusted-input surface -- hog's live "hog -s <port>" transaction stream --
// that doc/en/security.rst does not yet name alongside the RPC type-decoder
// and the fregion file reader, and none of the other harnesses here reach it.
//
// storage::Transaction has a constructor built for exactly this: "a
// non-persistent transaction over constant data (just used by remote
// consumers)" (include/hobbes/storage.H). That gives a zero-copy view over
// the fuzz input with no sockets or files involved.
//
// Setup (compiler + boot code + one compiled reader per statement type
// exercised) runs once, lazily, on the first input; each iteration after that is
// just a Transaction view plus a handful of native calls through
// already-JITed function pointers, so this should run about as fast as any
// harness here despite depending on the JIT.

#include <hobbes/hobbes.H>
#include <hobbes/storage.H>
#include <hobbes/eval/cc.H>

#include "../bin/hog/hstore_bridge.H"
#include "../bin/hog/session.H" // hog::checkStatementType, hog::checkWireType
#include "../bin/hog/boot/gen/boot.H" // hog::compileBootCode

#include <cstddef>
#include <cstdint>
#include <exception>
#include <string>
#include <vector>

using namespace hobbes;

namespace {

// (false if there was no value to read, as for WriteFn in bin/hog/session.C)
using ReadFn = bool (*)(storage::Transaction *);

// The most memory that one statement's values may be read into here.
//
// hog sets this for a session from the network (DecodeLimit in batchrecv.C, at
// 256MB or more), and without it hstoreCanMake answers yes to anything that is
// a size: none of what it does for an untrusted producer was reached from here.
//
// It is far lower than hog's, so that inputs of a few KB get to both sides of
// it with the large values below, and above the 4MB or so that 1MB of input
// can take as a value of the first three types, so that those are read as hog
// reads them.
const uint64_t maxStatementBytes = 8 * 1024 * 1024;

// A value that takes more memory than hstoreCanMake allows for without asking
// for its bytes (maxMemoryPastWire in bin/hog/limits.H): it takes 66004 bytes,
// so hstoreCanMake asks for 29 for each. (A value has 4104 in a transaction at
// least, and no more than that lets checkWireType accept the type.)
const char *const largeVariant = "|a:[:byte|4100:], b:[:byte|66000:]|";

// One compiled reader per statement type:
//  - the three shapes named in STRFR-433920's flaws
//     - an array of a FixedWidth element wider than a byte (the
//       elements-vs-bytes confusion)
//     - an array of a FixedWidth element exactly one byte wide (the
//       signed/unsigned wraparound in Transaction::canRead)
//     - an array of an element that is not FixedWidth (dynamic arrays never
//       are), which is allocated by its count and read an element at a time
//  - an array of large values, and one large value, for which hstoreCanMake
//    asks whether the transaction has the bytes they must have
const std::vector<ReadFn> &readers() {
  static const std::vector<ReadFn> fns = [] {
    static cc c; // cc's own constructor already loads the core prelude
    c.bind("hstoreCanRead", &hog::hstoreCanRead);
    c.bind("hstoreCanMake", &hog::hstoreCanMake);
    c.bind("hstoreUnsafeRead", &hog::hstoreUnsafeRead);
    c.bind("hstoreUnsafeReadFixedArray", &hog::hstoreUnsafeReadFixedArray);
    hog::compileBootCode(c);

    auto compileDiscard = [&](const std::string &ty) {
      // only a type that hog lets a producer on the network declare: the
      // readers rely on what these two refuse
      const MonoTypePtr t = c.readMonoType(ty);
      hog::checkStatementType("fuzz", t);
      hog::checkWireType("fuzz", t);

      // as session.C compiles it, but the value is dropped where hog stores it
      // -- we only care whether *reading* corrupts memory
      return c.compileFn<bool(storage::Transaction *)>(
          "txn", "hstoreStore(txn, (\\_.()) :: (" + ty + ") -> ())");
    };

    return std::vector<ReadFn>{
        compileDiscard("[long]"),
        compileDiscard("[byte]"),
        compileDiscard("[[byte]]"),
        compileDiscard(std::string("[") + largeVariant + "]"),
        compileDiscard(largeVariant),
    };
  }();
  return fns;
}

} // namespace

extern "C" int LLVMFuzzerTestOneInput(const uint8_t *data, size_t size) {
  const auto &fns = readers(); // first call pays the one-time JIT cost

  // The readers allocate what they read -- arrays, strings -- out of the
  // thread-local expression pool, which hobbes reclaims by resetting it rather
  // than by freeing each value. storeStatement in bin/hog/session.C does that
  // after each statement, and so does the loop below: an input has room for
  // tens of thousands of statements, and an array can be allocated for a
  // statement before its elements turn out not to be there, so what they
  // allocate between them has no useful bound (OSS-Fuzz 601049817).
  //
  // Scoped as well, because a reader can throw on malformed input, and the
  // allocations it made before throwing need reclaiming just the same.
  scoped_pool_reset resetPool;
  hog::DecodeLimit limit(maxStatementBytes);

  try {
    storage::Transaction txn(data, size);
    // mirrors the dispatch loop in bin/hog/session.C's initStorageSession:
    // read a uint32 id, run the reader picked out for it, repeat -- until
    // there is no value to read, since hog can't tell where the next statement
    // starts then and ignores the rest of the transaction
    while (txn.canRead(sizeof(uint32_t))) {
      uint32_t id = txn.read<uint32_t>();
      const bool read = fns[id % fns.size()](&txn);
      resetMemoryPool();
      if (!read) {
        break;
      }
    }
  } catch (const std::exception &) {
    // malformed input rejected cleanly -- expected, not a finding
  }

  return 0;
}
