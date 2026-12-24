
#include <hobbes/hobbes.H>
#include <hobbes/storage.H>
#include <hobbes/ipc/net.H>
#include <hobbes/util/str.H>
#include <hobbes/util/codec.H>
#include <hobbes/util/os.H>
#include <hobbes/util/perf.H>

#include <algorithm>
#include <atomic>
#include <functional>
#include <iostream>
#include <memory>
#include <mutex>
#include <thread>
#include <utility>
#include <vector>

#include <fcntl.h>
#include <glob.h>
#include <sys/stat.h>
#include <zlib.h>

#include "batchsend.H"
#include "network.H"
#include "session.H"
#include "stat.H"
#include "out.H"

using namespace hobbes;

namespace hog {

class openfd {
public:
  openfd(const std::string& path) : ofd(-1) {
    this->ofd = ::open(path.c_str(), O_RDONLY);
  }
  ~openfd() {
    if (this->ofd != -1) {
      ::close(this->ofd);
    }
  }
  explicit operator bool() const { return this->ofd != -1; }
  int fd() const { return this->ofd; }
private:
  int ofd;
};

struct Destination {
  Destination(const std::string& localdir, const std::string& hostport)
    : localdir(localdir), hostport(hostport), handshaked(false)
  {
  }

  const std::string          localdir;
  const std::string          hostport;
  std::unique_ptr<NetConnection> connection;
  bool                       handshaked;

  void markdown() {
    connection.reset();
    handshaked = false;
  }
};

std::ostream& operator<<(std::ostream& o, const std::vector<Destination>& xs) {
  o << "[";
  if (!xs.empty()) {
    auto x = xs.begin();
    o << "\"" << x->hostport << "\"";
    ++x;
    for (; x != xs.end(); ++x) {
      o << ", \"" << x->hostport << "\"";
    }
  }
  o << "]";
  return o;
}

void sendFileContents(NetConnection& connection, const openfd& sfd) {
  // send the entire file contents
  if (! connection.sendFile(sfd.fd())) {
    throw std::runtime_error(strerror(errno));
  }

  // make sure that we get an ack from the other side
  uint8_t ack = 0;
  const bool recv = connection.receive(&ack, sizeof(ack));
  if (!recv || ack != 1) {
    throw std::runtime_error("file transfer not acked on connection (" + str::from(ack) + ")");
  }
}

void sendSegmentFiles(NetConnection& connection, const std::string& localdir) {
  // poll for segment files, in the order of their numbers (which are padded,
  // so that is also the order of their names). Their times don't say: those
  // also change when the same file is removed for another destination.
  auto segfiles = hobbes::str::paths(localdir + "/segment-*.gz");
  std::sort(segfiles.begin(), segfiles.end());

  // try to send all segments in order and then discard them
  for (const auto& sfn : segfiles) {
    openfd f(sfn);
    if (f) {
      sendFileContents(connection, f);
      unlink(sfn.c_str());
    } else {
      out() << "couldn't open '" << sfn << "' (" << strerror(errno) << ")" << std::endl;
    }
  }
}

// what a sending process has to know about the session that it sends for
struct SenderFns {
  std::function<bool()> ready;     // can it start, or are there other sessions whose data goes first?
  std::function<bool()> done;      // is the reader gone, with nothing left to send?
  std::function<void()> checkDone; // throw ShutdownException if 'done'
  std::function<bool()> closed;    // once done, was everything that was read sent?
};

void sendInitMessage(NetConnection& connection, const std::string& groupName, const std::string& localdir, const SenderFns& fns) {
  // let's assume that an init message will eventually appear in this directory
  // we can just poll for it
  for (size_t polls = 0; true; ++polls) {
    // (asked before looking for the file, so that a reader which wrote it and then finished isn't missed)
    const bool done = fns.done();
    openfd sf(localdir + "/init.gz");
    if (sf) {
      sendString(connection, groupName);
      sendFileContents(connection, sf);
      break;
    }
    if (polls % 10 == 0) {
      out() << "waiting to send init message (" << strerror(errno) << ")" << std::endl;
    }
    if (done) {
      // a reader that failed before it had written an init message never will
      fns.checkDone();
    }
    sleep(1);
  }
}

void sendInitMessageToAll(const std::string& groupName, std::vector<Destination>& destinations, const SenderFns& fns) {
  for (auto & d : destinations) {
    if (!d.handshaked && d.connection) {
      try {
        sendInitMessage(*d.connection, groupName, d.localdir, fns);
        d.handshaked = true;
      } catch (const ShutdownException&) {
        throw;
      } catch (const std::exception& ex) {
        out() << "error while sending init message: " << ex.what() << std::endl;
        d.markdown();
      }
    }
  }
}

void sendSegmentFilesToAll(std::vector<Destination>& destinations, const SenderFns& fns) {
  bool yield = false;
  while (!yield) {
    for (auto & d : destinations) {
      if (d.handshaked && d.connection) {
        try {
          sendSegmentFiles(*d.connection, d.localdir);
        } catch (const std::exception& ex) {
          out() << "error while sending segment file: " << ex.what() << std::endl;
          d.markdown();
          yield = true;
        }
      } else {
        yield = true;
      }
    }

    static thread_local uint64_t count = 0;
    if ((++count % 16) == 0u) { // not checking on each idle cycle
      fns.checkDone();
    }
  }
}

void runConnectedSegmentSendingProcess(const std::string& groupName, std::vector<Destination>& destinations, const SenderFns& fns) {
  try {
    sendInitMessageToAll(groupName, destinations, fns);
    sendSegmentFilesToAll(destinations, fns);
  } catch (...) {
    for (auto & d : destinations) {
      d.markdown();
    }
    throw;
  }
}

void connect(std::vector<Destination>& destinations) {
  for (auto & d : destinations) {
    if (!d.connection) {
      try {
        d.connection = createNetConnection(d.hostport);
      } catch (std::exception& ex) {
        out() << "error during establishing connection to " << d.hostport << ": " << ex.what() << std::endl;
      }
    }
  }
}

void runSegmentSendingProcess(const size_t sessionHash, const std::string& groupName, std::vector<Destination>& destinations, const SenderFns& fns) {
  if (destinations.empty()) {
    out() << "no batchsend host specified, compressed segment files will accumulate locally" << std::endl;
  } else {
    const auto id = hobbes::storage::thisProcThread();
    StatFile::instance().tryLog(SenderState{hobbes::now(), sessionHash, id, SenderStatus::Enum::Suspended});

    while (!fns.ready()) {
      out() << "batchsend not ready, waiting on other sender(s)" << std::endl;
      sleep(10);
    }

    StatFile::instance().tryLog(SenderState{hobbes::now(), sessionHash, id, SenderStatus::Enum::Started});
    out() << "running segment sending process publishing to " << destinations << std::endl;

    while (true) {
      try {
        connect(destinations);
        runConnectedSegmentSendingProcess(groupName, destinations, fns);
      } catch (const ShutdownException& ex) {
        // (a session that isn't recorded as closed is one to recover)
        if (fns.closed()) {
          StatFile::instance().tryLog(SenderState{hobbes::now(), sessionHash, id, SenderStatus::Enum::Closed});
        }
        out() << ex.what() << std::endl;
        return;
      } catch (std::exception& ex) {
        out() << "error while trying to push data: " << ex.what() << std::endl;
      }
      sleep(10);
    }
  }
}

std::string segmentFileName(uint32_t seg) {
  std::string segidx = str::from(seg);
  if (segidx.size() < 10) {
    segidx = std::string(10 - segidx.size(), '0') + segidx;
  }
  return "segment-" + segidx + ".gz";
}

// read the complete transactions out of a segment file that may not have been
// finished (a process that is killed leaves what it was writing cut off
// anywhere), and give each of them to 'f'
static void readWholeTransactions(const std::string& path, const std::function<void(const std::vector<uint8_t>&)>& f) {
  std::unique_ptr<gzFile_s, int (*)(gzFile)> in(gzopen(path.c_str(), "rb"), &gzclose);
  if (!in) {
    throw std::runtime_error("couldn't read '" + path + "' (" + strerror(errno) + ")");
  }

  std::vector<uint8_t> txn;
  while (true) {
    size_t n = 0;
    if (gzread(in.get(), &n, sizeof(n)) != static_cast<int>(sizeof(n))) {
      return;
    }
    // (don't make room for more than there turns out to be)
    txn.clear();
    while (txn.size() < n) {
      const size_t have = txn.size();
      const size_t k    = std::min<size_t>(n - have, 1024 * 1024);
      txn.resize(have + k);
      if (gzread(in.get(), txn.data() + have, static_cast<unsigned int>(k)) != static_cast<int>(k)) {
        return;
      }
    }
    f(txn);
  }
}

// The session's files: what has been read is written to a current file, which
// is then published: given to each destination's directory under the name that
// its sender looks for. An error leaves what was read in some file, and is
// thrown.
//
// Hog can be killed at any point, and the next one to read this session then
// has to be able to tell what has been given to whom. So publishing takes
// these steps, in this order:
//   1. link the file into every destination's directory, by a name that its
//      sender doesn't look for yet
//   2. remove the file's own name
//   3. rename it to its final name at each destination
// and so as long as the current file exists, no destination has been given it,
// and once it doesn't, all that is left to do is the rest of the renaming.
struct BatchSendSession {
  gzFile                   buffer;
  uint32_t                 c;        // the number of the next segment to publish
  size_t                   sz;
  size_t                   clevel;
  std::string              groupName;
  std::string              dir;
  std::string              initfilename;
  std::string              tempfilename;
  std::string              bufferfilename; // which of those two 'buffer' is writing
  std::vector<Destination> destinations;
  std::thread              sendingThread;
  bool                     initialized;  // has this reader published its init message?
  std::atomic<bool>        readerAlive;
  std::atomic<bool>        readerFailed;
  std::atomic<bool>        unpublished;  // has the reader left anything in the current file?
  std::vector<const BatchSendSession*> detached;
  std::function<void()>    finalizer;

  BatchSendSession(const size_t sessionHash, const std::string& groupName, const std::string& dir, size_t clevel, const std::vector<std::string>& sendto, const std::vector<const BatchSendSession*>& detached, const std::function<void()>& finalizer)
    : buffer(nullptr), c(1), sz(0), groupName(groupName), dir(dir), initialized(false), readerAlive(true), readerFailed(false), unpublished(false), detached(detached), finalizer(finalizer) {
    for (const auto & hostport : sendto) {
      auto localdir = ensureDirExists(dir + "/" + hostport + "/");
      destinations.emplace_back(localdir, hostport);
    }

    this->clevel       = std::min<size_t>(9, std::max<size_t>(clevel, 1));
    this->initfilename = dir + "/.init.hstore.transactions";
    this->tempfilename = dir + "/.current.hstore.transactions";

    // Send what an earlier reader of this session had read but not published.
    // (An init message that it hadn't finished with is written again. A hog
    // from before that had a file of its own could also leave one in the
    // current file, but then there is none at any destination.)
    removePending("init.gz");
    if (!exists(this->tempfilename)) {
      finishPublishing();
    } else if (nonEmptyFile(this->tempfilename) && initPublished() && !publishedBefore()) {
      removePending("segment-*.gz");
      this->c = lastSegment() + 1;
      salvage();
    }

    // and go on after the last segment that is still to be sent
    removePending("segment-*.gz");
    this->c = lastSegment() + 1;

    allocFile(this->initfilename);

    SenderFns fns;
    fns.ready = [this]() {
      return std::all_of(this->detached.begin(), this->detached.end(), [](const BatchSendSession* s) {
        return s->completed();
      });
    };
    fns.done = [this]() { return !this->readerAlive && completed(); };
    fns.checkDone = [this, groupName]() {
      if (!this->readerAlive && completed()) {
        if (!this->readerFailed) {
          this->finalizer();
        }
        throw ShutdownException("Sender shutting down, group name: " + groupName + ", directory: " + this->dir);
      }
    };
    fns.closed = [this]() { return !this->unpublished; };

    const auto readerId = hobbes::storage::thisProcThread();
    this->sendingThread = std::thread([this, sessionHash, groupName, readerId, fns]() {
      try {
        const auto senderId = hobbes::storage::thisProcThread();
        std::vector<std::string> senderqueue;
        for (const auto *s : this->detached) {
          senderqueue.push_back(s->dir);
        }
        StatFile::instance().tryLog(SenderRegistration{hobbes::now(), sessionHash, readerId, senderId, this->dir, senderqueue});
        runSegmentSendingProcess(sessionHash, groupName, destinations, fns);
      } catch (const std::exception& ex) {
        // this is the whole of a thread, so an exception that left it would terminate hog
        out() << "error in batchsend process for group '" << groupName << "', segment files will accumulate in '" << this->dir << "': " << ex.what() << std::endl;
      }
    });
  }

  ~BatchSendSession() {
    if (this->buffer != nullptr) {
      gzclose(this->buffer);
    }
  }

  static bool exists(const std::string& path) {
    struct stat st;
    return ::lstat(path.c_str(), &st) == 0;
  }

  static bool nonEmptyFile(const std::string& path) {
    struct stat st;
    return ::stat(path.c_str(), &st) == 0 && S_ISREG(st.st_mode) && st.st_size > 0;
  }

  uint32_t lastSegment() const {
    uint32_t last = 0;
    for (const auto& d : this->destinations) {
      for (const auto& path : hobbes::str::paths(d.localdir + "/segment-*.gz")) {
        const size_t n = path.rfind("segment-") + strlen("segment-");
        last = std::max<uint32_t>(last, static_cast<uint32_t>(strtoul(path.c_str() + n, nullptr, 10)));
      }
    }
    return last;
  }

  bool initPublished() const {
    return std::any_of(this->destinations.begin(), this->destinations.end(), [](const Destination& d) {
      return nonEmptyFile(d.localdir + "/init.gz");
    });
  }

  // start a new file
  //
  // (never an existing one, which could have another name: to empty it here
  //  would empty the segment or init message that a destination was given)
  gzFile openForWriting(const std::string& path) const {
    unlink(path.c_str());
    const int fd = ::open(path.c_str(), O_WRONLY | O_CREAT | O_EXCL | O_CLOEXEC, 0666);
    if (fd < 0) {
      throw std::runtime_error("couldn't write '" + path + "' (" + strerror(errno) + ")");
    }
    gzFile f = gzdopen(fd, ("wb" + str::from(this->clevel)).c_str());
    if (f == nullptr) {
      close(fd);
      throw std::runtime_error("couldn't write '" + path + "' (out of memory)");
    }
    return f;
  }

  static void writeTo(gzFile f, const std::string& path, const void* d, size_t sz) {
    // (zlib takes lengths that fit an int, and says 0 for an error)
    const auto* p = reinterpret_cast<const uint8_t*>(d);
    while (sz > 0) {
      const size_t k = std::min<size_t>(sz, 1024 * 1024 * 1024);
      if (gzwrite(f, p, static_cast<unsigned int>(k)) != static_cast<int>(k)) {
        int err = 0;
        const std::string msg = gzerror(f, &err);
        throw std::runtime_error("failed to write to '" + path + "' (" + msg + ")");
      }
      p  += k;
      sz -= k;
    }
  }

  // (most errors are only found out about here, where the last of the data is written)
  static void closeWritten(gzFile f, const std::string& path) {
    const int rc = gzclose(f);
    if (rc != Z_OK) {
      throw std::runtime_error("failed to finish writing '" + path + "' (" + (rc == Z_ERRNO ? std::string(strerror(errno)) : "gz error " + str::from(rc)) + ")");
    }
  }

  void allocFile(const std::string& path) {
    this->buffer         = openForWriting(path);
    this->bufferfilename = path;
    this->sz             = 0;
  }

  // what a file is called at a destination until it can be sent
  static std::string pendingPrefix() { return ".pending."; }

  std::vector<std::string> pending(const std::string& pattern) const {
    std::vector<std::string> result;
    for (const auto& d : this->destinations) {
      for (const auto& path : hobbes::str::paths(d.localdir + "/" + pendingPrefix() + pattern)) {
        result.push_back(path);
      }
    }
    return result;
  }

  void removePending(const std::string& pattern) const {
    for (const auto& path : pending(pattern)) {
      unlink(path.c_str());
    }
  }

  // give every destination the file 'path' by this name, or none of them
  // (see above for how)
  void publish(const std::string& path, const std::string& name) {
    for (const auto& d : this->destinations) {
      const std::string pfilename = d.localdir + "/" + pendingPrefix() + name;
      if (link(path.c_str(), pfilename.c_str()) != 0) {
        const std::string err = strerror(errno);
        removePending(name);
        throw std::runtime_error("failed to publish '" + path + "' as '" + pfilename + "' (" + err + ")");
      }
    }
    if (unlink(path.c_str()) != 0) {
      const std::string err = strerror(errno);
      removePending(name);
      throw std::runtime_error("failed to remove '" + path + "', to publish it (" + err + ")");
    }
    finishPublishing();
  }

  void finishPublishing() {
    for (const auto& path : pending("*")) {
      const size_t      n  = path.rfind('/') + 1;
      const std::string to = path.substr(0, n) + path.substr(n + pendingPrefix().size());
      if (rename(path.c_str(), to.c_str()) != 0) {
        throw std::runtime_error("failed to publish '" + path + "' as '" + to + "' (" + strerror(errno) + ")");
      }
    }
  }

  void closeFile() {
    gzFile f = this->buffer;
    this->buffer = nullptr;
    closeWritten(f, this->bufferfilename);
  }

  void publishInit() {
    closeFile();
    // (a session that is recovered gets the init message that it already has, from the same queue)
    publish(this->initfilename, "init.gz");
    this->initialized = true;
    allocFile(this->tempfilename);
  }

  void publishSegment() {
    publish(this->tempfilename, segmentFileName(this->c));
    ++this->c;
  }

  void stepFile() {
    if (this->sz > 0) {
      closeFile();
      publishSegment();
      allocFile(this->tempfilename);
    }
  }

  // Earlier versions of hog linked the current file to its final names and then
  // removed it. If one was killed in between, the current file is a segment that
  // a destination has already: see that the others do. Returns false if that
  // isn't what the current file is.
  bool publishedBefore() {
    struct stat cur;
    if (::stat(this->tempfilename.c_str(), &cur) != 0 || cur.st_nlink < 2) {
      return false;
    }
    for (const auto& d : this->destinations) {
      for (const auto& path : hobbes::str::paths(d.localdir + "/segment-*.gz")) {
        struct stat st;
        if (::stat(path.c_str(), &st) == 0 && st.st_dev == cur.st_dev && st.st_ino == cur.st_ino) {
          const std::string name = path.substr(path.rfind('/') + 1);
          for (const auto& other : this->destinations) {
            const std::string to = other.localdir + "/" + name;
            if (link(this->tempfilename.c_str(), to.c_str()) != 0 && errno != EEXIST) {
              throw std::runtime_error("failed to publish '" + this->tempfilename + "' as '" + to + "' (" + strerror(errno) + ")");
            }
          }
          unlink(this->tempfilename.c_str());
          return true;
        }
      }
    }
    return false;
  }

  // publish the complete transactions of a current file that wasn't finished.
  // The receiver refuses a file that is cut off, and would refuse it for good.
  void salvage() {
    const std::string path = this->dir + "/.salvaged.hstore.transactions";
    size_t txns = 0;

    gzFile f = openForWriting(path);
    try {
      readWholeTransactions(this->tempfilename, [&](const std::vector<uint8_t>& txn) {
        const size_t n = txn.size();
        writeTo(f, path, &n, sizeof(n));
        writeTo(f, path, txn.data(), n);
        ++txns;
      });
    } catch (...) {
      gzclose(f);
      unlink(path.c_str());
      throw;
    }
    try {
      closeWritten(f, path);
    } catch (...) {
      unlink(path.c_str());
      throw;
    }

    if (txns == 0) {
      // nothing in it can be sent, but it isn't ours to say that nobody wants it
      unlink(path.c_str());
      out() << "nothing can be sent from an unfinished file for group '" << this->groupName << "', it is kept as '" << keepUnreadable() << "'" << std::endl;
      return;
    }

    // (the salvaged file takes the place of the current one before it is published,
    //  so that nobody finds one that was published next to the other, and sends both)
    if (rename(path.c_str(), this->tempfilename.c_str()) != 0) {
      const std::string err = strerror(errno);
      unlink(path.c_str());
      throw std::runtime_error("failed to replace '" + this->tempfilename + "' with what was salvaged from it (" + err + ")");
    }
    publishSegment();
    out() << "salvaged " << txns << " transaction(s) from an unfinished file for group '" << this->groupName << "' in '" << this->dir << "'" << std::endl;
  }

  // put the current file aside by a name that is free, and return that name
  std::string keepUnreadable() {
    const std::string base = this->tempfilename + ".unreadable";
    std::string path = base;
    for (size_t i = 2; link(this->tempfilename.c_str(), path.c_str()) != 0; ++i) {
      if (errno != EEXIST) {
        throw std::runtime_error("failed to keep '" + this->tempfilename + "' as '" + path + "' (" + strerror(errno) + ")");
      }
      path = base + "." + str::from(i);
    }
    unlink(this->tempfilename.c_str());
    return path;
  }

  void write(const uint8_t* d, size_t sz) {
    if (this->buffer == nullptr) {
      throw std::runtime_error("'" + this->bufferfilename + "' isn't open");
    }
    writeTo(this->buffer, this->bufferfilename, d, sz);
    this->sz += sz;
  }

  bool completed() const {
    return std::all_of(destinations.begin(), destinations.end(), [](const Destination& d) {
      glob_t g;
      auto ret = glob((d.localdir + "/segment-*.gz").c_str(), GLOB_NOSORT, nullptr, &g);
      if (ret == 0) {
        auto remaining = g.gl_pathc;
        globfree(&g);
        return remaining == 0;
      }
      return ret == GLOB_NOMATCH;
    });
  }

  void detach() {
    // wrap up and notify the sender
    this->stepFile();
    this->readerAlive = false;
  }

  // the reader has stopped on an error: send the transactions that it had read by then, and no more
  void fail() {
    // (until the init message is complete, the file being written isn't anything that could be sent)
    if (this->initialized) {
      try {
        if (this->buffer != nullptr) {
          gzFile f = this->buffer;
          this->buffer = nullptr;
          gzclose(f); // (whether or not this works, what is in the file is what there is to send)
        }
        if (!exists(this->tempfilename)) {
          finishPublishing();
        } else if (nonEmptyFile(this->tempfilename) && this->sz > 0) {
          // the error may have come in the middle of writing a transaction, so the file can't be sent as it is
          salvage();
        }
      } catch (const std::exception& ex) {
        this->unpublished = true;
        out() << "failed to send the last of what was read for group '" << this->groupName << "', it remains in '" << this->dir << "': " << ex.what() << std::endl;
      }
    }
    this->readerFailed = true;
    this->readerAlive  = false;
  }
};

void write(BatchSendSession* s, const uint8_t* d, size_t sz) {
  s->write(d, sz);
}

void write(BatchSendSession* s, const std::string& x) {
  size_t n = x.size();
  write(s, reinterpret_cast<const uint8_t*>(&n), sizeof(n));
  write(s, reinterpret_cast<const uint8_t*>(x.data()), n);
}

void write(BatchSendSession* s, const std::vector<uint8_t>& x) {
  size_t n = x.size();
  write(s, reinterpret_cast<const uint8_t*>(&n), sizeof(n));
  write(s, x.data(), n);
}

template <typename T>
  void write(BatchSendSession* s, T x) {
    write(s, reinterpret_cast<const uint8_t*>(&x), sizeof(x));
  }

static void initNetSession(BatchSendSession* s, const std::string&, const std::string&, storage::PipeQOS qos, storage::CommitMethod cm, const storage::statements& stmts) {
  // write init message data to our current batch send file
  write(s, static_cast<int>(qos));
  write(s, static_cast<int>(cm));

  write(s, stmts.size());
  for (const auto& stmt : stmts) {
    write(s, stmt.name);
    write(s, stmt.flags);
    write(s, stmt.fmtstr);
    write(s, stmt.file);
    write(s, stmt.line);
    write(s, stmt.id);
    write(s, stmt.type);
  }

  // mark the end of init message data
  s->publishInit();
}

struct SenderGroup {
  // (never destroyed: the threads that use these are not joined, and may still be running as the process exits)
  static std::vector<std::unique_ptr<BatchSendSession>>& senders;
  static std::vector<const BatchSendSession*>& detached;
  static std::mutex& mutex;

  static BatchSendSession* create(const size_t sessionHash, const std::string& name, const std::string& dir, size_t clevel, const std::vector<std::string>& sendto, const std::function<void()>& finalizeSenderF) {
    std::lock_guard<std::mutex> _{mutex};

    auto it = std::find_if_not(detached.begin(), detached.end(), [](const BatchSendSession* s) { return s->completed(); });
    detached.erase(detached.begin(), it);

    senders.push_back(std::make_unique<BatchSendSession>(sessionHash, name, dir, clevel, sendto, detached, finalizeSenderF));

    return senders.back().get();
  }

  static void detach(BatchSendSession* sender) {
    std::lock_guard<std::mutex> _{mutex};
    sender->detach();
    detached.push_back(sender);
  }

  static void fail(BatchSendSession* sender) {
    sender->fail(); // (which can take a while, and is nobody else's business)
    std::lock_guard<std::mutex> _{mutex};
    detached.push_back(sender);
  }
};

std::vector<std::unique_ptr<BatchSendSession>>& SenderGroup::senders = *new std::vector<std::unique_ptr<BatchSendSession>>();
std::vector<const BatchSendSession*>& SenderGroup::detached = *new std::vector<const BatchSendSession*>();
std::mutex& SenderGroup::mutex = *new std::mutex();

std::string makeSessionDir(const std::string& groupDir, const hobbes::storage::ProcThread& readerId) {
  const std::string base = ensureDirExists(groupDir + "/") + "tmp_" + str::from(readerId.first) + "-" + str::from(readerId.second);
  std::string dir = base;
  for (size_t i = 2; mkdir(dir.c_str(), S_IRWXU | S_IRWXG | S_IRWXO) != 0; ++i) {
    if (errno != EEXIST) {
      throw std::runtime_error("Failed to make directory '" + dir + "' with error: " + strerror(errno));
    }
    dir = base + "." + str::from(i);
  }
  return dir + "/";
}

void pushLocalData(const hobbes::storage::QueueConnection& qc, const size_t sessionHash, const std::string& groupName, const std::string& partialDir, const std::string& fullDir, const hobbes::storage::ProcThread& readerId, const hobbes::storage::WaitPolicy wp, const RunMode& runMode, std::atomic<bool>& conn, const std::function<void()>& finalizeSenderF) {
  auto *sn = SenderGroup::create(sessionHash, groupName, fullDir, runMode.clevel, runMode.sendto, finalizeSenderF);
  const long batchsendtime = runMode.batchsendtime * 1000;
  const size_t batchsendsize = std::max<size_t>(10*1024*1024, runMode.batchsendsize);
  long t0 = hobbes::time();

  std::function<void()> batchCheckF;
  if (batchsendtime == 0) {
    batchCheckF = [&]() { if (sn->sz >= batchsendsize) sn->stepFile(); };
  } else {
    batchCheckF = [&]() {
      long t1 = hobbes::time();
      if (((t1-t0) >= batchsendtime) || sn->sz >= batchsendsize) {
        sn->stepFile();
        t0 = t1;
      }
    };
  }

  auto timeoutF = [&](const hobbes::storage::reader& reader) {
    if (!conn && (*reader.config().wstate == PRIV_HSTORE_STATE_READER_WAITING || reader.pageUndecided())) {
      // if we are here, the client is disconnected and the queue is drained
      // (or its next page was never given a state, so can't be read)
      // detach tcp send session synchronously and shut down the reader
      SenderGroup::detach(sn);
      throw ShutdownException("SHM reader shutting down, name: " + qc.shmname);
    } else {
      batchCheckF();
    }
  };

  auto initFn = [&](storage::PipeQOS qos, storage::CommitMethod cm, const storage::statements& ss) {
    initNetSession(sn, groupName, partialDir, qos, cm, ss);
    return [&](storage::Transaction& txn) {
      write(sn, txn.size());
      write(sn, txn.ptr(), txn.size());
      batchCheckF();
    };
  };

  StatFile::instance().tryLog(ReaderState{hobbes::now(), sessionHash, readerId, ReaderStatus::Enum::Started});

  try {
    storage::runReadProcessWithTimeout(qc, wp, initFn, batchsendtime, timeoutF);
  } catch (const ShutdownException& ex) {
    out() << ex.what() << std::endl;
  } catch (...) {
    // the sending thread goes on until it knows that no more data is coming
    SenderGroup::fail(sn);
    StatFile::instance().tryLog(ReaderState{hobbes::now(), sessionHash, readerId, ReaderStatus::Enum::Closed});
    throw;
  }
  StatFile::instance().tryLog(ReaderState{hobbes::now(), sessionHash, readerId, ReaderStatus::Enum::Closed});
}

}

