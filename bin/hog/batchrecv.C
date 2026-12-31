#define ZLIB_CONST

#include <hobbes/hobbes.H>
#include <hobbes/net.H> // claimedLengthStep
#include <hobbes/eval/hlock.H>
#include <hobbes/storage.H>
#include <hobbes/util/str.H>
#include <hobbes/util/os.H>

#include <algorithm>
#include <chrono>
#include <iostream>
#include <thread>
#include <vector>

#include <zlib.h>

#include "network.H"
#include "limits.H"
#include "session.H"
#include "hstore_bridge.H"
#include "stat.H"
#include "path.H"
#include "typecost.H"
#include "out.H"

using namespace hobbes;

namespace hog {

struct gzbuffer {
  z_stream zin;
  std::vector<uint8_t>*  outb;
  size_t   off;
  size_t   avail;
  bool     ended;
  InflatedByteCounter inflated;

  gzbuffer(const std::vector<uint8_t>& inb, std::vector<uint8_t>* outb, uint64_t maxInflatedBytes)
    :outb(outb),
     off(0),
     avail(0),
     ended(false),
     inflated(maxInflatedBytes)
  {
    memset(&this->zin, 0, sizeof(this->zin));
    this->zin.zalloc    = Z_NULL;
    this->zin.zfree     = Z_NULL;
    this->zin.opaque    = Z_NULL;
    this->zin.next_in   = const_cast<uint8_t*>(inb.data());
    this->zin.avail_in  = inb.size();
    
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wold-style-cast"
    checkZLibRC(inflateInit2(&this->zin, 15 | 32)); // window bits + ENABLE_ZLIB_GZIP
#pragma GCC diagnostic pop
    // the first chunk is inflated by the first eof()/read(), not here: if it
    // raised from the constructor there would be no destructor to run
    // inflateEnd, and the zlib state would be leaked
  }

  ~gzbuffer() {
    inflateEnd(&this->zin);
  }

  bool eof() {
    if (this->avail > 0) {
      return false;
    } else {
      decompressChunk();
      // nothing more comes out of a stream that has ended, and also out of
      // one that stops short where inflate has nothing yet to give (after its
      // header, say). Only the first is the end of the batch: a file that was
      // cut off is not all there, wherever it was cut, and is refused as one
      // cut off further on is.
      if (this->avail == 0 && !this->ended) {
        throw std::runtime_error("gzip segment stops before the end of its compressed data");
      }
      return this->avail == 0;
    }
  }

  void checkZLibRC(int status) {
    // Z_NEED_DICT is positive but is not progress: inflate produces nothing
    // more until a preset dictionary is supplied, and nothing here supplies
    // one, so such a stream would otherwise read as an empty, complete batch
    if (status < 0 || status == Z_NEED_DICT) {
      throw std::runtime_error("failed to decompress out of gzip segment (" + str::from(status) + ")");
    }
  }

  void decompressChunk() {
    this->zin.next_out  = outb->data();
    this->zin.avail_out = outb->size();
    int rc = Z_OK;
    while (true) {
      // hand checkZLibRC the return code itself: comparing it against zero first
      // reduced every result to 0 or 1, so a corrupt segment was never reported
      rc = inflate(&this->zin, Z_NO_FLUSH);
      checkZLibRC(rc);

      // a segment file the sender re-opened for append (batchsend allocFile,
      // after a restart) is a sequence of gzip members, and inflate stops at
      // the end of each one; with input still unread, start on the next member
      // -- and keep filling this chunk if it has room -- rather than treating
      // the first member's end as the end of the batch
      if (rc == Z_STREAM_END && this->zin.avail_in > 0) {
        checkZLibRC(inflateReset(&this->zin));
        if (this->zin.avail_out > 0) {
          continue;
        }
      }
      break;
    }
    // (the compressed data has ended when its last member has, with nothing after it)
    this->ended = rc == Z_STREAM_END && this->zin.avail_in == 0;
    this->off   = 0;
    this->avail = this->outb->size() - this->zin.avail_out;

    // a small compressed frame can inflate to an arbitrarily large one, and a
    // whole batch is decoded before any of it is applied, so without a bound
    // here a sender within the frame limit can still name any amount of
    // memory. Count what this batch has produced and enforce the receiver's
    // configured segment limit.
    this->inflated.add(this->avail);
  }

  void read(uint8_t* b, size_t n) {
    size_t k = 0;
    while (k < n) {
      if (this->avail > 0) {
        size_t j = std::min<size_t>(this->avail, n - k);
        memcpy(b + k, this->outb->data() + this->off, j);
        k += j;
        this->off   += j;
        this->avail -= j;
      } else {
        decompressChunk();
        if (avail == 0) {
          throw std::runtime_error("invalid input, cannot read requested " + str::from(n) + " bytes");
        }
      }
    }
  }
};

void read(gzbuffer* in, uint8_t* b, size_t n) {
  in->read(b, n);
}

#if defined(__APPLE__) && defined(__MACH__)
void read(gzbuffer* in, size_t*   n) { read(in, reinterpret_cast<uint8_t*>(n), sizeof(*n)); }
#endif
void read(gzbuffer* in, uint32_t* n) { read(in, reinterpret_cast<uint8_t*>(n), sizeof(*n)); }
void read(gzbuffer* in, uint64_t* n) { read(in, reinterpret_cast<uint8_t*>(n), sizeof(*n)); }

// a length read out of the stream is trusted no further than the data behind
// it: grow a piece at a time as that data is actually read, so a length the
// stream cannot back fails on the read that runs out rather than sizing the
// allocation first (the same reasoning as the transaction reads below)
template <typename C>
void readSized(gzbuffer* in, C* x) {
  size_t n = 0;
  read(in, &n);

  x->clear();
  for (size_t k = 0; k < n; ) {
    size_t j = hobbes::net::claimedLengthStep<uint8_t>(k, n);
    x->resize(k + j);
    read(in, reinterpret_cast<uint8_t*>(&(*x)[0]) + k, j);
    k += j;
  }
}

void read(gzbuffer* in, std::string* x) {
  readSized(in, x);
}

void read(gzbuffer* in, std::vector<uint8_t>* x) {
  readSized(in, x);
}

void read(gzbuffer* in, storage::statements* stmts) {
  size_t n = 0;
  read(in, &n);

  for (size_t i = 0; i < n; ++i) {
    storage::statement s;
    read(in, &s.name);
    read(in, &s.flags);
    read(in, &s.fmtstr);
    read(in, &s.file);
    read(in, &s.line);
    read(in, &s.id);
    read(in, &s.type);

    // the name is untrusted here and is treated as code downstream -- bound
    // as a symbol and spliced into hobbes source that gets compiled -- so it
    // has to be an identifier, which is all a producer emits, and none of the
    // names that hog uses itself. (It is checked again in initStorageSession,
    // see checkStatementTypes.)
    checkStatementName(s.name);

    stmts->push_back(s);
  }
}

// The types are untrusted as well: see checkStatementType in session.H, which
// is asked again in initStorageSession (local sessions reach it another way).
// Refusing them here too keeps the wire gate and the compile-sink gate
// enforcing the same invariant. What checkWireType refuses, and what would cost
// too much, is refused only here.
static void checkStatementTypes(const storage::statements& stmts, uint64_t maxSessionCost, bool compressed) {
  // every type decoded below is entered in the process-wide type memo, whether
  // or not it is accepted, and only its description is kept: let go of them
  // all on every way out of here
  CompactMTypeMemoryAtExit compactAfter;
  CompileCost              cost(maxSessionCost, compressed);

  for (const auto& s : stmts) {
    cost.addDescription(s.name, s.type.size());

    // (decoding reads through plain pointers into types, which another
    // connection must not be compacting meanwhile)
    hlock _;
    const MonoTypePtr sty = decode(s.type);
    checkStatementType(s.name, sty);
    checkWireType(s.name, sty);

    // preparing for these types holds up every other producer that wants to
    // start a session, so bound what one message can ask for. This is the only
    // gate for that: a local session is declared by a process that is trusted
    // with the queue it shares with this one, and starts however long it takes.
    cost.addStatement(s.name, sty);
  }
}

DEFINE_STRUCT(
  RecvConnection,
  (hobbes::datetimeT, datetime),
  (std::string,       remoteHost),
  (int,               remotePort)
);

void runRecvConnection(SessionGroup* sg, std::unique_ptr<NetConnection> connection, const std::string& dir, uint64_t maxSegmentBytes, uint64_t maxSessionCost) {
  std::vector<uint8_t> outb, txn;

  const uint8_t ack = 1;

  // nothing may leave this function by exception: it is the whole of a detached
  // thread, where an escaped exception terminates hog rather than this session
  try {
    outb.resize(1 * 1024 * 1024); // reserve 1MB for buffering

    // get the log group for incoming data
    const std::string group = receiveString(*connection, std::min(maxSegmentBytes, maxGroupNameBytes));

    // the group name is attacker-controlled and is substituted into a filesystem
    // path; reject anything that is not a single, non-hidden path component so a
    // client cannot direct storage outside the configured data directory
    if (!isValidGroupName(group)) {
      throw std::runtime_error("rejected log session: invalid group name");
    }

    // get the (compressed) init message data
    std::vector<uint8_t> inb = receiveBuffer(*connection, maxSegmentBytes);
    gzbuffer zb(inb, &outb, maxSegmentBytes);

    uint32_t qos, cm;
    read(&zb, &qos);
    read(&zb, &cm);

    // these select how a session is stored and are cast to enumerations below,
    // so only the values that the enumerations have are accepted
    if (qos != storage::Reliable && qos != storage::Unreliable) {
      throw std::runtime_error("rejected log session: invalid QOS");
    }
    if (cm != storage::AutoCommit && cm != storage::ManualCommit) {
      throw std::runtime_error("rejected log session: invalid commit method");
    }

    storage::statements stmts;
    read(&zb, &stmts);

    // checking types takes the compiler lock, and so waits for any session
    // that is being prepared. Where a session is ready for exactly these
    // statements, they have been checked already (with the same limit, so if
    // they are compiled again, as they are where that session has failed, it
    // is for no more than was allowed)
    if (!hasSessionReadyFor(sg, stmts)) {
      checkStatementTypes(stmts, maxSessionCost, storesCompressed(sg));
    }

    // Acknowledge the validated session description, but do not allocate a
    // persistent storage session until the first non-empty data segment has
    // decoded completely. A segment that will be retried must not allocate a
    // new file, mappings, and JIT bindings on every connection attempt.
    connection->send(&ack, sizeof(ack));

    // Decode each complete segment before allocating or writing storage.
    //
    // a batch is decoded in full before any of it is applied: inflate can only
    // report a corrupt segment when it reaches the trailer (that is where the
    // CRC is), and a batch applied up to that point and then rejected would be
    // applied again when the sender resends it. The sender steps a segment at
    // ~10 MB of log data, so a decoded batch is small next to the receive
    // buffers already held here.
    ProcessTxnF txnF;
    std::vector<size_t> txnLens;

    DecodeLimit decodedLimit(maxDecodedBytes(maxSegmentBytes));

    while (true) {
      receiveIntoBuffer(*connection, &inb, maxSegmentBytes);
      gzbuffer zb(inb, &outb, maxSegmentBytes);

      txn.clear();
      txnLens.clear();
      while (!zb.eof()) {
        uint64_t n = 0;
        read(&zb, &n);

        // the length is read from the stream and is trusted no further than
        // the data behind it: the buffer grows a piece at a time as that data
        // is actually read, so a length the stream cannot back fails on the
        // read that runs out, rather than sizing the buffer first (where an
        // absurd length would wrap the sum, and the copy would run off the end)
        size_t off = txn.size();
        for (size_t k = 0; k < n; ) {
          size_t j = hobbes::net::claimedLengthStep<uint8_t>(k, n);
          txn.resize(off + k + j);
          read(&zb, txn.data() + off + k, j);
          k += j;
        }
        txnLens.push_back(static_cast<size_t>(n));
      }

      if (!txnLens.empty()) {
        if (!txnF) {
          txnF = appendStorageSession(sg, instantiateDir(group, dir), static_cast<storage::PipeQOS>(qos), static_cast<storage::CommitMethod>(cm), stmts);

          // record the fact that this connection now has a storage session
          StatFile::instance().log(RecvConnection{hobbes::now(), connection->remoteHost(), connection->remotePort()});
        }

        size_t off = 0;
        for (size_t n : txnLens) {
          storage::Transaction stxn(txn.data() + off, n);
          txnF(stxn);
          off += n;
        }
      }

      connection->send(&ack, sizeof(ack));
    }
  } catch (std::exception& ex) {
    out() << "terminating log session with error: " << ex.what() << std::endl;
  } catch (...) {
    out() << "terminating log session with error: unknown exception" << std::endl;
  }
}

void startRecvConnection(SessionGroup* sg, std::unique_ptr<NetConnection> connection, const std::string& dir, uint64_t maxSegmentBytes, uint64_t maxSessionCost) {
  // Each connection owns its worker. Detaching means the C++ runtime reaps
  // the thread as soon as it finishes instead of retaining every completed
  // worker in a process-lifetime vector.
  std::thread([sg, connection = std::move(connection), dir, maxSegmentBytes, maxSessionCost]() mutable {
    runRecvConnection(sg, std::move(connection), dir, maxSegmentBytes, maxSessionCost);
  }).detach();
}

[[noreturn]] void runRecvServer(std::unique_ptr<NetServer> server, const std::string& dir, bool consolidate, hobbes::StoredSeries::StorageMode sm, uint64_t maxSegmentBytes, uint64_t maxSessionCost) {
  SessionGroup* sg = makeSessionGroup(consolidate, sm);

  while (true) {
    auto conn = server->accept();
    if (conn) {
      // a thread that can't be started (the process is out of threads or
      // memory) costs only that connection, and this loop goes on accepting:
      // whichever of 'conn' and the thread's own copy holds the connection
      // when std::thread throws closes it. Unhandled, the exception would
      // leave this function, which runs as the whole of a thread, and
      // terminate hog.
      try {
        startRecvConnection(sg, std::move(conn), dir, maxSegmentBytes, maxSessionCost);
      } catch (std::exception& ex) {
        out() << "failed to start a thread for network connection: " << ex.what() << std::endl;
      }
    } else {
      // (errno is read before out(), which may change it)
      const int err = errno;
      out() << "failed to accept network connection: " << strerror(err) << std::endl;

      // a failure that persists (out of descriptors, say) would otherwise
      // spin this loop for as long as it lasted; this holds it, and the line
      // logged above, to ten a second
      std::this_thread::sleep_for(std::chrono::milliseconds(100));
    }
  }
}

std::thread pullRemoteDataT(const std::string& dir, const std::string& listenport, bool consolidate, hobbes::StoredSeries::StorageMode sm, uint64_t maxSegmentBytes, uint64_t maxSessionCost) {
  return std::thread([=](){
    runRecvServer(createNetServer(listenport), dir, consolidate, sm, maxSegmentBytes, maxSessionCost);
  });
}

bool pullRemoteData(const std::string& dir, const std::string& listenport, bool consolidate, hobbes::StoredSeries::StorageMode sm, uint64_t maxSegmentBytes, uint64_t maxSessionCost) {
  try {
    auto recvThread = pullRemoteDataT(dir, listenport, consolidate, sm, maxSegmentBytes, maxSessionCost);
    return true;
  } catch (std::exception& ex) {
    out() << "failed to run receive server @ " << listenport << ": " << ex.what() << std::endl;
    return false;
  }
}

}
