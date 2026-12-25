/*
 * recovery.H : provides utilities to recover information from the hogstat log,
 * detect potential faults, and to attempt to complete/recover operations
 */

#ifndef HOG_RECOVERY_H_INCLUDED
#define HOG_RECOVERY_H_INCLUDED

#include <cstddef>
#include <string>
#include <utility>
#include <vector>

#include <hobbes/reflect.H>
#include <hobbes/storage.H>
#include <hobbes/util/time.H>

#include "stat.H"

namespace hog {

void detectFaultAndRecover();

// logged when a recovery has sent all that a reader and its sender had left
//
// 'originalSessionTime' is the time of the sender's registration, which tells
// that sender from another one with the same thread ids in its session. (A
// hog from before thread ids were taken to repeat wrote the time at which the
// session started there, and went by the ids alone.)
DEFINE_STRUCT(SessionRecovered,
  (hobbes::datetimeT, datetime),
  (size_t, sessionHash),
  (hobbes::storage::ProcThread, senderId),
  (hobbes::storage::ProcThread, readerId),
  (hobbes::datetimeT, originalSessionTime)
);

// What follows decides, from the records of ONE session of hog (those with
// its session hash) which of its readers and senders are still to be finished.
// Each list of records is in the order in which it is in the stat file, which
// is the order in which the records were logged: records are referred to by
// their place in their list.
//
// A reader registers its queue and group under its thread id and then starts
// a sender, which registers its directory with the reader's id and its own.
// The ids are all that these records share, and a thread id is used again once
// its thread has ended, so within one session several readers can have one id
// and so can several senders. Records with one id are told apart by when they
// were logged.

// Which reader started each sender?
//
// A sender goes with the last reader to have registered with its reader id at
// or before the time of its own registration (of two at the same time, the one
// logged last). If the clock was set back between the two, so that there is no
// such reader, it goes with the only reader that has its reader id, if there
// is just one. A sender is left unpaired if
//   * no reader has its reader id,
//   * several have and none of them is dated at or before it,
//   * another sender would get the same reader (a reader starts one sender, so
//     at least one of the two would be read from the wrong queue), or
//   * several readers have its reader id and another sender with that id is
//     unpaired for one of the reasons above (the reader that this one was
//     given may be the one that the other is missing).
// An unpaired sender can't be recovered: there is no telling which queue to
// read into its directory, and reading another group's would file that
// group's records as this one's.
//
// The times have to do because registrations of readers and of senders are
// kept apart in the stat file, each kind in its own order, so nothing but
// their times says which came first. With a clock that only goes forward and
// every reader's registration in the file, the pairs are right. What can go
// wrong, and what is caught:
//   * A reader's registration is missing (it could not be written): its
//     sender follows an earlier reader of the id. Caught if that reader has a
//     sender in the file (two senders with one reader), not if it has none.
//   * The clock was set back within a session, between registrations with one
//     reader id. Caught where it leaves a sender with no reader, or two
//     senders with one. NOT caught where, besides, a registration with that
//     id is missing or a reader started no sender (its session failed before
//     that): then every sender can have a reader of its own by the times, and
//     one of them the wrong one. For example a reader (time 100) and its
//     sender (110), the clock set back, and a reader with the same id (105)
//     that started no sender: the sender is paired with the second reader.
struct ReaderSenderPairing {
  using Pair = std::pair<size_t, size_t>; // (reader, sender)
  std::vector<Pair>   pairs;    // in the order of the senders
  std::vector<size_t> unpaired; // senders
};
ReaderSenderPairing pairSendersWithReaders(const std::vector<ReaderRegistration>& readers, const std::vector<SenderRegistration>& senders);

// Had the sender 'senders[sender]' sent all that it had when it ended?
//
// It had if the last state logged for it is 'Closed'. The states logged with a
// sender's id are its own if they are dated from its registration on, and
// before the next registration in the file with the same sender id. The first
// to register with an id also has the states dated before its registration,
// so with no id used twice, every state of the id counts whatever the clock
// did (as it always has). Where the clock was set back so that the times
// leave a sender no state, it is taken not to have closed, and is recovered
// again, which finds nothing left to do.
bool senderWasClosed(const std::vector<SenderRegistration>& senders, const std::vector<SenderState>& states, size_t sender);

// Has an earlier recovery finished the sender 'senders[sender]'?
//
// It has if a record with its ids has the time of its registration. A record
// with its ids and a time that is the registration time of no sender with
// these ids was written by an earlier hog, which went by the ids alone, and
// counts for every sender with these ids (as it always has).
bool senderWasRecovered(const std::vector<SenderRegistration>& senders, const std::vector<SessionRecovered>& recovered, size_t sender);

// what to do about one session
struct SessionRecoveryPlan {
  std::vector<ReaderSenderPairing::Pair> recover;     // (reader, sender) to finish, in the order of the senders
  std::vector<size_t>                    leftInPlace; // senders that are unfinished too, but can't be paired with a reader
};
SessionRecoveryPlan planSessionRecovery(const std::vector<ReaderRegistration>& readers, const std::vector<SenderRegistration>& senders, const std::vector<SenderState>& states, const std::vector<SessionRecovered>& recovered);

// In which order to do the recoveries of one session, given in the order of
// their senders: those of a round are started together, and a round once the
// readers of the round before it are done. A recovery starts a round if
// 'afterEarlier' says so (its sender waited for the senders before it), or if
// one in the round so far reads the same queue or writes to the same
// directory: a queue has one read index and a directory has one file of
// transactions being written.
//
// (Only the reading takes turns. The sender of an earlier round may still be
// sending from a directory when a later round opens it.)
struct RecoveryRead {
  std::string shmName;
  std::string directory;
  bool        afterEarlier;
};
std::vector<std::vector<size_t>> recoveryRounds(const std::vector<RecoveryRead>& reads);

}

#endif

