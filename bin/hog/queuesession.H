/*
 * queuesession : run the session that reads one producer's queue, and contain its errors
 */

#ifndef HOG_QUEUESESSION_H_INCLUDED
#define HOG_QUEUESESSION_H_INCLUDED

#include <atomic>
#include <cstdint>
#include <functional>
#include <set>
#include <string>
#include <hobbes/storage.H>

namespace hog {

using QueueSessionF = std::function<void(const hobbes::storage::QueueConnection&)>;

// Holds a queue's segment for as long as something reads it, then closes its
// descriptor and unmaps it. Nothing else lets go of a segment: one that stays
// mapped keeps its pages in this process after its producer has exited and
// unlinked it, when there is no file left to remove.
//
// Readers are given 'forReaders()', the connection without its descriptor,
// because a storage::reader closes the descriptor it is given and several may
// be made for one queue, one after another.
class HeldQueue {
public:
  explicit HeldQueue(const hobbes::storage::QueueConnection& qc);
  ~HeldQueue();
  HeldQueue(const HeldQueue&) = delete;
  HeldQueue& operator=(const HeldQueue&) = delete;

  const hobbes::storage::QueueConnection& forReaders() const { return this->sqc; }

  // leave the segment as it is (something else has taken it over)
  void disown();
private:
  int                              shfd;
  hobbes::storage::QueueConnection sqc;
};

// A queue has one read index, and its reader keeps the transaction that it is
// putting together in one file named for the queue. So a queue can have one
// reader, and a second one takes pages from the first and writes over its
// transaction.
//
// A claim marks a segment as being read, from when its registration is
// accepted until its reader has ended. Segments are told apart by the file,
// not by its name: a thread id used again within a process names a new
// segment as the one of the thread that exited, whose reader may still have
// that one, and the new segment needs a reader of its own. A second name for
// a segment that is being read must not get it a second reader.
class QueueClaim {
public:
  explicit QueueClaim(const hobbes::storage::QueueConnection& qc);
  ~QueueClaim();
  QueueClaim(const QueueClaim&) = delete;
  QueueClaim& operator=(const QueueClaim&) = delete;

  // false if the segment already had a reader when this was made
  bool held() const;

  // the reader has ended (a segment can then be claimed again)
  void release();
private:
  struct Id {
    uint64_t    dev = 0;
    uint64_t    ino = 0;
    std::string name;
    bool operator<(const Id& rhs) const;
  };
  Id   id;
  bool isHeld = false;

  static std::set<Id>& claimed();
};

// Run 'session' to read the queue 'qc' of a producer in group 'groupName'.
// This is the whole body of a reader thread: nothing is thrown out of it, as
// an exception that left the thread would terminate hog and with it the
// sessions of every other producer and group.
//
// If the session ends with an error, the error is logged with the name of the
// group, and then whatever the producer puts in its queue is discarded for as
// long as it is connected ('conn'). A queue that nobody reads fills up, and a
// producer with reliable storage then waits for room in it: it would be
// stopped for good by an error that it has no way to learn of. Closing its
// connection instead would not help, since a producer that finds itself
// disconnected registers the same queue again, to be refused again.
//
// A producer that connects again gets a new session, whatever happened to the
// last one.
//
// 'qc.shfd' is closed and the segment is unmapped when this returns (see
// HeldQueue). The session is given a connection without the descriptor,
// because a storage::reader closes the descriptor it is given.
void runQueueSession(const std::string& groupName, const hobbes::storage::QueueConnection& qc, hobbes::storage::WaitPolicy wp, const std::atomic<bool>& conn, const QueueSessionF& session);

}

#endif
