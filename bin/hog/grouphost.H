/*
 * grouphost : accept the queues that producers register for a group, and start and end their readers
 */

#ifndef HOG_GROUPHOST_H_INCLUDED
#define HOG_GROUPHOST_H_INCLUDED

#include <algorithm>
#include <atomic>
#include <functional>
#include <map>
#include <memory>
#include <string>
#include <thread>
#include <vector>

#include <sys/types.h>

#include <hobbes/storage.H>

#include "config.H"
#include "session.H"

namespace hog {

// the thread that reads one queue. 'done' is the last thing that the thread
// sets, so the event loop can tell when joining it will not wait.
struct QueueReader {
  std::string                        queue; // the name of its shared memory
  std::shared_ptr<std::atomic<bool>> done;
  std::thread                        thread;
};

struct RegInfo {
  // shared with this connection's readers, which poll it to learn that the
  // connection has gone, and may still be doing so after this is erased
  std::shared_ptr<std::atomic<bool>> connected{std::make_shared<std::atomic<bool>>(false)};
  std::vector<QueueReader> readers;
  uid_t peerUid = 0;
  hobbes::storage::SharedMemAccess access = hobbes::storage::SharedMemAccess::Owner;

  // The version word (4 bytes) and each registration message (17 bytes) used to
  // be read with blocking fdreads inside the single-threaded event loop, so a
  // client that connected and then sent fewer bytes than a whole field -- a
  // port scan, a stalled process, a half-written message -- parked the loop
  // until it went away, and every other group's connections stalled with it
  // (STRFR-434002, the hog registration-socket leg). Both fields are fixed
  // size, so read progress is just how many of the current field's bytes are in
  // yet; the partial field waits here between event-loop wake-ups.
  bool        versioned = false; // has the 4-byte version been read and accepted?
  std::string buf;               // bytes of the field currently being read
};

// The readers of connections that have closed. A reader ends when it has seen
// that its connection has gone and has nothing left that it can read, and when
// that happens is up to its producer: a queue that stays busy keeps it
// reading. Closing a connection used to join its readers on the event loop,
// which kept every group waiting for as long as one reader took. They are
// kept here instead, and joined when they say that they are done (a byte on
// 'wake' has the event loop look).
//
// The join also kept a queue from getting a second reader while its first was
// still emptying it, when a producer registered again after its connection
// was dropped. Such a registration now waits here until that reader has
// ended.
struct RetiredReaders {
  struct Deferred {
    std::string                        queue;
    std::shared_ptr<std::atomic<bool>> connected; // of the connection that asked
    std::function<void()>              registerF;
  };

  int                      wake[2] = {-1, -1};
  std::vector<QueueReader> readers;
  std::vector<Deferred>    deferred;

  bool reading(const std::string& queue) const {
    return std::any_of(this->readers.begin(), this->readers.end(), [&](const QueueReader& r) { return r.queue == queue; });
  }
};

// the connections to one group's socket, by descriptor
using GroupConnections = std::map<int, RegInfo>;

// make the pipe that readers say they are done on, and have the event loop
// join retired readers when one does
void watchRetiredReaders(RetiredReaders&);

// join the retired readers that have ended, then make the registrations that
// were waiting for them (the event loop does this, see watchRetiredReaders)
void reapRetiredReaders(RetiredReaders&);

// Listen for producers of 'groupName' and start a reader in 'sg' for each
// queue that one registers. Returns the socket that is listened on, which the
// event loop has a handler for. 'm', 'reg' and 'retired' are used by that
// handler, so have to outlive it.
//
// An accept() that fails for want of something (descriptors, memory) leaves
// the connection waiting and the socket readable, and the event loop calls a
// handler for as long as its socket is readable. So after such a failure the
// socket is not watched until this thread's next tick, at most 100ms later:
// one attempt for each tick, with the rest of the event loop served
// meanwhile. The failure is said once for as long as the error stays the
// same, and one line says when connections are accepted again.
//
// 'acceptF' takes a connection from the socket as accept() does (returning -1
// and setting errno if it can't). It is accept() unless a test gives another.
using AcceptF = std::function<int(int)>;
int hostGroup(SessionGroup* sg, size_t sessionHash, const std::string& groupName, const RunMode& m, GroupConnections& reg, RetiredReaders& retired, const AcceptF& acceptF = AcceptF());

// how many times this thread has gone back to watching a group's socket that
// it had left after a failed accept() (a test counts what the handler does
// against this)
size_t groupHostsWatchedAgain();

// stop listening for a group: take the handler of the socket that hostGroup
// returned from the event loop, and close it (on the thread that hosts it)
void closeGroupHost(int host);

// as hostGroup, with a session group made for the purpose
int runGroupHost(size_t sessionHash, const std::string& groupName, const RunMode& m, GroupConnections& reg, RetiredReaders& retired);

// close a producer's connection and retire its readers
void teardownGroupHostConn(int c, GroupConnections& reg, RetiredReaders& retired);

}

#endif
