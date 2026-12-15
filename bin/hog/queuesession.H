/*
 * queuesession : run the session that reads one producer's queue, and contain its errors
 */

#ifndef HOG_QUEUESESSION_H_INCLUDED
#define HOG_QUEUESESSION_H_INCLUDED

#include <atomic>
#include <functional>
#include <string>
#include <hobbes/storage.H>

namespace hog {

using QueueSessionF = std::function<void(const hobbes::storage::QueueConnection&)>;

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
// 'qc.shfd' is closed when this returns. The session is given a connection
// without it, because a storage::reader closes the descriptor it is given.
void runQueueSession(const std::string& groupName, const hobbes::storage::QueueConnection& qc, hobbes::storage::WaitPolicy wp, const std::atomic<bool>& conn, const QueueSessionF& session);

}

#endif
