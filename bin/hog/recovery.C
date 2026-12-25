#include <algorithm>
#include <ostream>
#include <thread>
#include <vector>
#include <utility>
#include <string>
#include <hobbes/storage.H>
#include <hobbes/fregion.H>
#include <hobbes/reflect.H>
#include <hobbes/util/time.H>

#include "batchsend.H"
#include "queuesession.H"
#include "config.H"
#include "out.H"
#include "recovery.H"
#include "stat.H"

namespace hog {

// what one session of hog logged, each list in the order of the stat file
struct RecoveredDetails {
  ProcessEnvironment processEnvironment;
  std::vector<ReaderRegistration> readerRegistrations;
  std::vector<SenderRegistration> senderRegistrations;
  std::vector<SenderState> senderStates;
  std::vector<SessionRecovered> sessionsRecovered;
};

ReaderSenderPairing pairSendersWithReaders(const std::vector<ReaderRegistration>& readers, const std::vector<SenderRegistration>& senders) {
  const size_t none = readers.size();

  // the reader that each sender goes with by its id and time
  std::vector<size_t> readerOf(senders.size(), none);
  std::vector<size_t> sendersOf(readers.size(), 0);
  for (size_t s = 0; s < senders.size(); ++s) {
    size_t withId = 0, onlyWithId = none, lastBefore = none;
    for (size_t r = 0; r < readers.size(); ++r) {
      if (readers[r].readerId != senders[s].readerId) {
        continue;
      }
      ++withId;
      onlyWithId = r;
      // (of readers with one time, the one logged last is the last)
      if (readers[r].datetime.value <= senders[s].datetime.value && (lastBefore == none || readers[r].datetime.value >= readers[lastBefore].datetime.value)) {
        lastBefore = r;
      }
    }

    if (lastBefore != none) {
      readerOf[s] = lastBefore;
    } else if (withId == 1) {
      readerOf[s] = onlyWithId;
    }
    if (readerOf[s] != none) {
      ++sendersOf[readerOf[s]];
    }
  }

  // a reader has one sender, and every sender had a reader
  const auto resolved = [&](size_t s) {
    return readerOf[s] != none && sendersOf[readerOf[s]] == 1;
  };

  // If a reader id has several readers and the times don't give each of its
  // senders a reader of its own, then the times can't be trusted for any of
  // them: the reader that one sender was given may be the one that another
  // sender is missing.
  const auto trusted = [&](size_t s) {
    size_t withId = 0;
    for (const ReaderRegistration& r : readers) {
      if (r.readerId == senders[s].readerId) { ++withId; }
    }
    if (withId < 2) {
      return true;
    }
    for (size_t o = 0; o < senders.size(); ++o) {
      if (senders[o].readerId == senders[s].readerId && !resolved(o)) {
        return false;
      }
    }
    return true;
  };

  ReaderSenderPairing result;
  for (size_t s = 0; s < senders.size(); ++s) {
    if (resolved(s) && trusted(s)) {
      result.pairs.emplace_back(readerOf[s], s);
    } else {
      result.unpaired.push_back(s);
    }
  }
  return result;
}

bool senderWasClosed(const std::vector<SenderRegistration>& senders, const std::vector<SenderState>& states, size_t sender) {
  const SenderRegistration& reg = senders[sender];

  // the registrations with this sender id that come before and after this one
  bool   registeredBefore = false;
  size_t next             = senders.size();
  for (size_t s = 0; s < senders.size(); ++s) {
    if (s != sender && senders[s].senderId == reg.senderId) {
      if (s < sender) {
        registeredBefore = true;
      } else {
        next = s;
        break;
      }
    }
  }

  // Sender states should be temporally ordered earliest->latest
  bool closed = false;
  for (const SenderState& state : states) {
    if (state.id != reg.senderId) {
      continue;
    }
    if (registeredBefore && state.datetime.value < reg.datetime.value) {
      continue;
    }
    if (next != senders.size() && state.datetime.value >= senders[next].datetime.value) {
      continue;
    }
    closed = state.status.value == SenderStatus::Enum::Closed;
  }
  // (a sender that registered but never logged a state, as one that died
  // before its first status record, is not closed)
  return closed;
}

bool senderWasRecovered(const std::vector<SenderRegistration>& senders, const std::vector<SessionRecovered>& recovered, size_t sender) {
  const SenderRegistration& reg = senders[sender];

  for (const SessionRecovered& rec : recovered) {
    if (rec.senderId != reg.senderId || rec.readerId != reg.readerId) {
      continue;
    }
    if (rec.originalSessionTime.value == reg.datetime.value) {
      return true;
    }
    const bool forAnotherSender = std::any_of(senders.begin(), senders.end(), [&](const SenderRegistration& other) {
      return other.senderId == rec.senderId && other.readerId == rec.readerId && other.datetime.value == rec.originalSessionTime.value;
    });
    if (!forAnotherSender) {
      return true;
    }
  }
  return false;
}

SessionRecoveryPlan planSessionRecovery(const std::vector<ReaderRegistration>& readers, const std::vector<SenderRegistration>& senders, const std::vector<SenderState>& states, const std::vector<SessionRecovered>& recovered) {
  const auto unfinished = [&](size_t s) {
    return !senderWasClosed(senders, states, s) && !senderWasRecovered(senders, recovered, s);
  };

  const ReaderSenderPairing pairing = pairSendersWithReaders(readers, senders);
  SessionRecoveryPlan plan;
  for (const ReaderSenderPairing::Pair& p : pairing.pairs) {
    if (unfinished(p.second)) {
      plan.recover.push_back(p);
    }
  }
  for (const size_t s : pairing.unpaired) {
    if (unfinished(s)) {
      plan.leftInPlace.push_back(s);
    }
  }
  return plan;
}

std::vector<std::vector<size_t>> recoveryRounds(const std::vector<RecoveryRead>& reads) {
  std::vector<std::vector<size_t>> rounds;
  for (size_t i = 0; i < reads.size(); ++i) {
    bool together = !rounds.empty() && !reads[i].afterEarlier;
    if (together) {
      for (const size_t o : rounds.back()) {
        if (reads[o].shmName == reads[i].shmName || reads[o].directory == reads[i].directory) {
          together = false;
        }
      }
    }
    if (!together) {
      rounds.emplace_back();
    }
    rounds.back().push_back(i);
  }
  return rounds;
}

template<typename T>
static std::vector<T> retrieveFromStats(hobbes::fregion::reader& r) {
  std::vector<T> ts;

  auto& data = r.series<T>(T::_hmeta_struct_type_name());
  T t;
  while (data.next(&t)) {
    ts.emplace_back(std::move(t));
  }

  return ts;
}

template <typename T>
static std::vector<T> findRelatedData(const size_t sessionHash, const std::vector<T>& ts) {
  std::vector<T> found;
  for (const T& t : ts) {
    if (t.sessionHash == sessionHash) {
      found.push_back(t);
    }
  }
  return found;
}

static std::vector<RecoveredDetails> recoverSessionInformation() {
  // algorithmic complexity of this pretty poor, but this should be a one-time
  // startup cost, and thus reasonable.
  std::vector<RecoveredDetails> allDetails;
  auto reader = hobbes::fregion::reader(StatFile::instance().filename());

  const std::vector<ProcessEnvironment> allProcessEnvironments = retrieveFromStats<ProcessEnvironment>(reader);
  const std::vector<SenderRegistration> allSenderRegistrations = retrieveFromStats<SenderRegistration>(reader);
  const std::vector<ReaderRegistration> allReaderRegistrations = retrieveFromStats<ReaderRegistration>(reader);
  const std::vector<SenderState> allSenderStates = retrieveFromStats<SenderState>(reader);
  const std::vector<SessionRecovered> allSessionsRecovered = retrieveFromStats<SessionRecovered>(reader);
  for (const ProcessEnvironment& processEnvironment : allProcessEnvironments) {
    // we don't care about previous recovery sessions
    if (SessionType::Enum::Recovery == processEnvironment.sessionType) {
      continue;
    }
    RecoveredDetails details;
    details.processEnvironment = processEnvironment;

    const auto& sessionHash = processEnvironment.sessionHash;
    details.readerRegistrations = findRelatedData(sessionHash, allReaderRegistrations);
    details.senderRegistrations = findRelatedData(sessionHash, allSenderRegistrations);
    details.senderStates        = findRelatedData(sessionHash, allSenderStates);
    details.sessionsRecovered   = findRelatedData(sessionHash, allSessionsRecovered);

    allDetails.push_back(details);
  }
  
  return allDetails;
}

static RunMode resumeConfig(const std::vector<std::string>& args) {
  std::vector<const char*> converted;
  converted.reserve(args.size());
  for (const std::string& arg : args) {
    converted.push_back(arg.c_str());
  }
  return config(converted.size(), converted.data());
}

struct RecoveryTask {
  const hobbes::storage::ProcThread writerId;
  const hobbes::storage::ProcThread readerId;
  const hobbes::storage::ProcThread senderId;
  const std::string shmName;
  const std::string groupName;
  const std::string processDateDirectory;
  const std::vector<std::string> senderQueue;
  const hobbes::datetimeT senderRegistered; // which tells the sender from others with its ids
};

struct RecoveryTaskGroup {
  const hog::RunMode runMode;
  const size_t sessionHash;
  const std::vector<std::string> argv;
  const hobbes::datetimeT startTime;
  const std::vector<RecoveryTask> recoveryTasks;
};

static std::ostream& operator<<(std::ostream& os, const hobbes::storage::ProcThread& pt) {
  os << "( "
    << pt.first << ":" << pt.second
    << " )";

  return os;
}

static std::ostream& operator<<(std::ostream& os, const RecoveryTask& recoveryTask) {
  os << "RecoveryTask { "
    << "Writer Id: " << recoveryTask.writerId
    << ", Reader Id: " << recoveryTask.readerId
    << ", Sender Id: " << recoveryTask.senderId
    << ", Group Name: " << recoveryTask.groupName
    << ", SHM Name: " << recoveryTask.shmName
    << ", Directory: " << recoveryTask.processDateDirectory
    << ", Sender Queue: " << recoveryTask.senderQueue
    << " }";

  return os;
}

static std::ostream& operator<<(std::ostream& os, const RecoveryTaskGroup& recoveryTaskGroup) {
  os << "RecoveryTaskGroup { "
    << "Run Mode: " << recoveryTaskGroup.runMode
    << ", Session Hash: " << recoveryTaskGroup.sessionHash
    << ", Argv: " << recoveryTaskGroup.argv
    << ", Start Time: " << hobbes::showDateTime(recoveryTaskGroup.startTime.value)
    << ", Recovery Tasks: " << recoveryTaskGroup.recoveryTasks
    << " }";

  return os;
}

static std::vector<RecoveryTask> getTasksRequiringRecovery(const RecoveredDetails& recoveredDetails) {
  std::vector<RecoveryTask> tasks;

  const SessionRecoveryPlan plan = planSessionRecovery(recoveredDetails.readerRegistrations, recoveredDetails.senderRegistrations, recoveredDetails.senderStates, recoveredDetails.sessionsRecovered);

  for (const ReaderSenderPairing::Pair& p : plan.recover) {
    const ReaderRegistration& readerReg = recoveredDetails.readerRegistrations[p.first];
    const SenderRegistration& senderReg = recoveredDetails.senderRegistrations[p.second];

    tasks.emplace_back(RecoveryTask{
      readerReg.writerId,
      senderReg.readerId,
      senderReg.senderId,
      readerReg.shmname,
      readerReg.groupName,
      senderReg.directory,
      senderReg.senderqueue,
      senderReg.datetime});
  }

  for (const size_t s : plan.leftInPlace) {
    const SenderRegistration& senderReg = recoveredDetails.senderRegistrations[s];
    // (nothing marks such a session as dealt with, so this is said for as long as the stat file has it)
    out() << "can't recover the log session that was sending from '" << senderReg.directory << "': "
          << "the stat file doesn't say which queue its reader " << senderReg.readerId << " (sender registered at " << hobbes::showDateTime(senderReg.datetime.value) << ") was reading. "
          << "hog will not send the files left in that directory (init.gz and segment-*.gz in its directory for each destination, and .current.hstore.transactions): "
          << "they stay there until they are sent or removed by other means, and this is said each time hog starts while '" << StatFile::instance().filename() << "' has this session" << std::endl;
  }

  return tasks;
}

static void restartReaderSender(const RecoveryTask& recoveryTask, const RunMode& runMode, const size_t sessionHash, const std::function<void()>& finalizeSender) {
  std::atomic<bool> isConnected;
  isConnected = false;

  // (the segment is let go of when its reader is done, or when it can't be started)
  const HeldQueue held(hobbes::storage::consumeQueue(recoveryTask.shmName));
  const hobbes::storage::QueueConnection& qc = held.forReaders();

  StatFile::instance().log(ReaderRegistration{hobbes::now(), sessionHash, recoveryTask.writerId, recoveryTask.readerId, qc.shmname, recoveryTask.groupName});

  pushLocalData(qc, sessionHash, recoveryTask.groupName, recoveryTask.processDateDirectory, recoveryTask.processDateDirectory, recoveryTask.readerId, hobbes::storage::Platform, runMode, isConnected, finalizeSender);
}

static void performGroupRecovery(const std::vector<RecoveryTaskGroup>& recoveryTaskGroups) {
  const auto currentSessionHash = createSessionHash(hobbes::now(), hobbes::storage::thisProcThread());
  // Do all grouped tasks in parallel, but each group serially
  for (const auto& recoveryTaskGroup : recoveryTaskGroups) {
    out() << "Recovering " << recoveryTaskGroup << std::endl;
    hog::StatFile::instance().log(hog::ProcessEnvironment{hobbes::now(), currentSessionHash, hobbes::string::from(recoveryTaskGroup.runMode), recoveryTaskGroup.argv, SessionType::Enum::Recovery});

    // Tasks are started in their order, those of a round at the same time,
    // and a round once the readers of the one before are done. A round ends
    // before a sender that originally waited for other senders (dumb logic,
    // can eventually be replaced with smart logic) to ensure intrasession
    // ordering, and before a task with a queue or a directory that a task of
    // the round has (see recoveryRounds).
    const std::vector<RecoveryTask>& tasks = recoveryTaskGroup.recoveryTasks;
    std::vector<RecoveryRead> reads;
    for (const auto& task : tasks) {
      reads.push_back(RecoveryRead{task.shmName, task.processDateDirectory, !task.senderQueue.empty()});
    }

    for (const auto& round : recoveryRounds(reads)) {
      std::vector<std::thread> groupThreads;
      for (const size_t t : round) {
        const RecoveryTask& recoveryTask = tasks[t];
        groupThreads.emplace_back([&recoveryTask, &recoveryTaskGroup, &currentSessionHash] () {
          const auto& recoveredSessionHash = recoveryTaskGroup.sessionHash;
          const auto& runMode = recoveryTaskGroup.runMode;
          // the copy-captures in the below lambda are important as sender outlives this scope
          try {
            restartReaderSender(recoveryTask, runMode, currentSessionHash, [recoveryTask, recoveredSessionHash]() {
              // log that this session was recovered so later recovery session don't repeat
              // (with the time of its sender's registration: see SessionRecovered)
              StatFile::instance().log(SessionRecovered{hobbes::now(), recoveredSessionHash, recoveryTask.senderId, recoveryTask.readerId, recoveryTask.senderRegistered});
            });
          } catch (const std::exception& ex) {
            // this is the whole of a thread, so an exception that left it would
            // terminate hog. The session's shared memory may just be gone (its
            // host has restarted, say), which must not keep hog from starting.
            out() << "failed to recover log session for group '" << recoveryTask.groupName << "' (queue '" << recoveryTask.shmName << "'), anything it had still to send remains in '" << recoveryTask.processDateDirectory << "': " << ex.what() << std::endl;
          }
        });
      }

      // block until all readers are done for this round
      for (auto& t : groupThreads) {
        t.join();
      }
    }
  }
}

void detectFaultAndRecover() {
  // Ensure that the statfile has the type information we assume is present
  // (prevents a spurious exception being thrown in the reader later)
  StatFile::instance().ensureAvailable<ProcessEnvironment>();
  StatFile::instance().ensureAvailable<ReaderRegistration>();
  StatFile::instance().ensureAvailable<SenderRegistration>();
  StatFile::instance().ensureAvailable<ReaderState>();
  StatFile::instance().ensureAvailable<SenderState>();
  StatFile::instance().ensureAvailable<SessionRecovered>();

  // in temporal order, recover run info and attempt to finish all
  // readers/senders that were not properly completed
  const std::vector<RecoveredDetails> allRecoveredDetails = recoverSessionInformation();

  // group the recovery tasks into sets of independent tasks (reader/sender pair) in temporal order
  std::vector<RecoveryTaskGroup> recoveryTaskGroups;
  for (const RecoveredDetails& recoveredDetails : allRecoveredDetails) {
    // reconfigure
    RunMode runMode = resumeConfig(recoveredDetails.processEnvironment.argv);

    // we only care about batchsend session info (for now)
    if (runMode.t != RunMode::batchsend) {
      continue;
    }

    const std::vector<RecoveryTask> tasks = getTasksRequiringRecovery(recoveredDetails);
    // ignore groups with no associable tasks
    if (!tasks.empty()) {
      recoveryTaskGroups.emplace_back(RecoveryTaskGroup{runMode,
        recoveredDetails.processEnvironment.sessionHash,
        recoveredDetails.processEnvironment.argv,
        recoveredDetails.processEnvironment.startTime,
        tasks});
    }
  }
  
  performGroupRecovery(recoveryTaskGroups);
}

}

