/*
 * batchsend : write structured data to a remote process in (compressed) batches
 */

#ifndef HOG_BATCHSEND_H_INCLUDED
#define HOG_BATCHSEND_H_INCLUDED

#include <atomic>
#include <functional>
#include <string>
#include <hobbes/storage.H>

#include "config.H"

namespace hog {

// make the directory for the files of a new session, below that of its group
//
// It is named after the thread that reads the session. Those IDs are reused, and
// files that an earlier session left there were not read with this session's
// types, so a directory that exists is left alone and this one gets another name.
std::string makeSessionDir(const std::string& groupDir, const hobbes::storage::ProcThread& readerId);

// queue what arrives on a producer's queue to be sent, until it disconnects.
// Any other end is an error, and is thrown (see runQueueSession). What had
// been read by then is still sent, but 'finalizeSenderF' is only called after
// everything that was read without an error has been sent.
//
// When the producer has disconnected and everything has been sent, nothing is
// kept for the session: the file it was writing is closed when its reader
// ends (and removed, if nothing is in it), and the rest is let go of when its
// sender does.
void pushLocalData(const hobbes::storage::QueueConnection& qc, const size_t sessionHash, const std::string& groupName, const std::string& partialDir, const std::string& fullDir, const hobbes::storage::ProcThread& readerId, const hobbes::storage::WaitPolicy wp, const RunMode& runMode, std::atomic<bool>& conn, const std::function<void()>& finalizeSenderF = []() {});

// how many sessions made by pushLocalData there are now: those that are still
// being read, or still have something to send
size_t batchSendSessions();

}

#endif

