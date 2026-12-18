#include <hobbes/storage.H>

#include <stdexcept>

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
// nothing to save, and a queue whose write index is corrupt never is empty.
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

void runQueueSession(const std::string& groupName, const storage::QueueConnection& qc, storage::WaitPolicy wp, const std::atomic<bool>& conn, const QueueSessionF& session) {
  struct CloseFD {
    int fd;
    ~CloseFD() { if (fd >= 0) { ::close(fd); } }
  } closeFD{qc.shfd};

  storage::QueueConnection sqc = qc;
  sqc.shfd = -1;

  try {
    session(sqc);
  } catch (const std::exception& ex) {
    discardAfterError(groupName, sqc, wp, conn, ex.what());
  } catch (...) {
    discardAfterError(groupName, sqc, wp, conn, "unknown exception");
  }
}

}
