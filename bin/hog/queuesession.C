#include <hobbes/storage.H>

#include <cerrno>
#include <cstring>
#include <mutex>
#include <set>
#include <stdexcept>
#include <tuple>

#include <sys/mman.h>
#include <sys/stat.h>
#include <unistd.h>

#include "queuesession.H"
#include "session.H"
#include "out.H"

namespace hog {

using namespace hobbes;

// take pages out of a queue without reading them until its producer
// disconnects, and return how many there were
//
// (this doesn't wait for the queue to be empty, as a session does: there is
// nothing to save, and a queue that its producer keeps writing to never is.
// It can stop in the middle of a transaction, which the queue takes note of
// for its next reader: see storage::reader)
static size_t discardQueue(const storage::QueueConnection& qc, storage::WaitPolicy wp, const std::atomic<bool>& conn) {
  storage::reader rd(qc, wp);
  size_t pages = 0;

  auto timeoutF = [&conn]() {
    if (!conn) {
      throw ShutdownException("producer disconnected");
    }
  };

  try {
    while (conn) {
      rd.discardPage(1000000000UL, timeoutF);
      ++pages;
    }
  } catch (const ShutdownException&) {
  }
  return pages;
}

static void discardAfterError(const std::string& groupName, const storage::QueueConnection& qc, storage::WaitPolicy wp, const std::atomic<bool>& conn, const std::string& err) {
  out() << "error in log session for group '" << groupName << "', this session has ended (queue '" << qc.shmname << "'): " << err << std::endl;
  if (!conn) {
    return;
  }

  out() << "discarding what is logged for group '" << groupName << "' to queue '" << qc.shmname << "' until its producer disconnects" << std::endl;
  try {
    const size_t pages = discardQueue(qc, wp, conn);
    out() << "discarded " << pages << " page(s) logged for group '" << groupName << "' to queue '" << qc.shmname << "'" << std::endl;
  } catch (const std::exception& ex) {
    // (the queue itself is corrupt, so there is no telling what to take out of it)
    out() << "can't discard what is logged for group '" << groupName << "' to queue '" << qc.shmname << "', its producer may block: " << ex.what() << std::endl;
  }
}

HeldQueue::HeldQueue(const storage::QueueConnection& qc) : shfd(qc.shfd), sqc(qc) {
  this->sqc.shfd = -1;
}

void HeldQueue::disown() {
  this->shfd       = -1;
  this->sqc.data   = nullptr;
  this->sqc.datasz = 0;
}

HeldQueue::~HeldQueue() {
  if (this->sqc.data != nullptr && this->sqc.datasz != 0) {
    ::munmap(this->sqc.data, this->sqc.datasz);
  }
  if (this->shfd >= 0) {
    ::close(this->shfd);
  }
}

// (registrations are handled on the thread of the event loop, and each reader ends on its own)
namespace {
std::mutex& claimsMutex() {
  static std::mutex m;
  return m;
}
}

std::set<QueueClaim::Id>& QueueClaim::claimed() {
  static std::set<Id> s;
  return s;
}

bool QueueClaim::Id::operator<(const Id& rhs) const {
  return std::tie(this->dev, this->ino, this->name) < std::tie(rhs.dev, rhs.ino, rhs.name);
}

QueueClaim::QueueClaim(const storage::QueueConnection& qc) {
  struct stat sb;
  if (::fstat(qc.shfd, &sb) < 0) {
    throw std::runtime_error("Failed to stat shared memory for '" + qc.shmname + "': " + strerror(errno));
  }

  // (where a shared memory object is given no file number, its name has to do.
  // File numbers in shared memory could repeat on Linux before 5.9, after 2^32
  // files had been made there: a segment that shared one with a segment being
  // read would not be read until that reader had ended)
  if (sb.st_ino != 0) {
    this->id.dev = static_cast<uint64_t>(sb.st_dev);
    this->id.ino = static_cast<uint64_t>(sb.st_ino);
  } else {
    this->id.name = qc.shmname;
  }

  std::lock_guard<std::mutex> lk(claimsMutex());
  this->isHeld = claimed().insert(this->id).second;
}

QueueClaim::~QueueClaim() {
  release();
}

bool QueueClaim::held() const {
  std::lock_guard<std::mutex> lk(claimsMutex());
  return this->isHeld;
}

void QueueClaim::release() {
  std::lock_guard<std::mutex> lk(claimsMutex());
  if (this->isHeld) {
    claimed().erase(this->id);
    this->isHeld = false;
  }
}

void runQueueSession(const std::string& groupName, const storage::QueueConnection& qc, storage::WaitPolicy wp, const std::atomic<bool>& conn, const QueueSessionF& session) {
  HeldQueue held(qc);
  const storage::QueueConnection& sqc = held.forReaders();

  try {
    session(sqc);
  } catch (const std::exception& ex) {
    discardAfterError(groupName, sqc, wp, conn, ex.what());
  } catch (...) {
    discardAfterError(groupName, sqc, wp, conn, "unknown exception");
  }
}

}
