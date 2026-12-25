#include <hobbes/storage.H>
#include <hobbes/events/events.H>
#include <hobbes/util/str.H>
#include <hobbes/util/time.H>

#include <algorithm>
#include <atomic>
#include <chrono>
#include <functional>
#include <iterator>
#include <map>
#include <memory>
#include <stdexcept>
#include <string>
#include <thread>
#include <vector>

#include <cerrno>
#include <cstring>
#include <fcntl.h>
#include <sys/socket.h>
#include <unistd.h>

#include "grouphost.H"
#include "config.H"
#include "local.H"
#include "batchsend.H"
#include "queuesession.H"
#include "session.H"
#include "stat.H"
#include "path.H"
#include "out.H"

namespace hog {

// have the event loop look at the retired readers
void wakeForRetiredReaders(int wake) {
  if (::write(wake, "", 1) < 0) {
    // the pipe is full: the event loop has yet to look, and will
  }
}

void cleanup(RegInfo& reg, RetiredReaders& retired) {
  // tell hog readers to complete, and leave them to it
  *reg.connected = false;
  for (auto& reader : reg.readers) {
    retired.readers.push_back(std::move(reader));
  }
  reg.readers.clear();

  // (the registrations of this connection that were waiting for a retired reader)
  retired.deferred.erase(
    std::remove_if(retired.deferred.begin(), retired.deferred.end(), [&](const RetiredReaders::Deferred& d) { return d.connected == reg.connected; }),
    retired.deferred.end()
  );

  // (one of those readers may have ended already, and the byte that said so has been read)
  wakeForRetiredReaders(retired.wake[1]);
}

void watchRetiredReaders(RetiredReaders& retired) {
  // neither end of this pipe may block: a reader has to be able to finish
  // whatever the event loop is doing, and the loop reads until it is empty
  if (::pipe(retired.wake) != 0 ||
      ::fcntl(retired.wake[0], F_SETFL, O_NONBLOCK) == -1 ||
      ::fcntl(retired.wake[1], F_SETFL, O_NONBLOCK) == -1) {
    throw std::runtime_error("Failed to make a pipe for queue readers to report on: " + std::string(strerror(errno)));
  }
  hobbes::registerEventHandler(retired.wake[0], [&retired](int) { reapRetiredReaders(retired); });
}

void reapRetiredReaders(RetiredReaders& retired) {
  char woken[64];
  while (::read(retired.wake[0], woken, sizeof(woken)) > 0) {
  }

  for (auto r = retired.readers.begin(); r != retired.readers.end();) {
    if (*r->done) {
      r->thread.join();
      r = retired.readers.erase(r);
    } else {
      ++r;
    }
  }

  // (registering can close its connection, which changes 'deferred': see cleanup)
  auto ready = std::stable_partition(retired.deferred.begin(), retired.deferred.end(), [&](const RetiredReaders::Deferred& d) { return retired.reading(d.queue); });
  std::vector<RetiredReaders::Deferred> ds(std::make_move_iterator(ready), std::make_move_iterator(retired.deferred.end()));
  retired.deferred.erase(ready, retired.deferred.end());
  for (auto& d : ds) {
    if (!*d.connected) {
      continue;
    }
    if (retired.reading(d.queue)) {
      // (one of the registrations just made closed a connection whose reader has this queue)
      retired.deferred.push_back(std::move(d));
    } else {
      d.registerF();
    }
  }
}

// the writer that a registration message names
hobbes::storage::ProcThread groupHostQueueWriter(const std::string& hdr) {
  uint64_t pid = 0, tid = 0;
  std::memcpy(&pid, hdr.data() + 1, sizeof(pid));
  std::memcpy(&tid, hdr.data() + 1 + sizeof(pid), sizeof(tid));
  return hobbes::storage::ProcThread{pid, tid};
}

// register one queue for a group from a registration message that has fully
// arrived. This is the former body of evalGroupHostConnection with the reads
// lifted out: 'hdr' is the 17 bytes a client's registerSHMAlloc sends -- a
// command byte then a ProcThread {pid, tid} -- and the queue's data itself
// flows through shared memory on a reader thread, not over this socket.
void registerGroupHostQueue(SessionGroup* sg, const size_t sessionHash, const std::string& groupName, const RunMode& m, RegInfo& reg, RetiredReaders& retired, const std::string& hdr) {
  const auto cmd = static_cast<uint8_t>(hdr[0]);
  auto wp = static_cast<hobbes::storage::WaitPolicy>(0x1 & (cmd >> 1));

  const hobbes::storage::ProcThread writerId = groupHostQueueWriter(hdr);
  out() << "queue registered for group '" << groupName << "' from " << writerId.first << ":" << writerId.second << ", cmd " << static_cast<int>(cmd) << std::endl;

  auto qc = hobbes::storage::consumeQueue(hobbes::storage::sharedMemName(groupName, writerId),
                                          reg.peerUid, reg.access);

  // until a reader thread has the queue, it is let go of here
  std::unique_ptr<HeldQueue> unread(new HeldQueue(qc));

  // A queue that is being read already is not given a second reader (see
  // QueueClaim). This is not an error on the connection: closing it would stop
  // the readers of every other queue that its process has registered, and the
  // process would register them all again. The registration is not kept for
  // later, either: a producer registers a queue again when it finds that it
  // has been disconnected, and the reader of a connection that has closed is
  // waited for by name before this is reached (see evalGroupHostConnection).
  const auto claim = std::make_shared<QueueClaim>(qc);
  if (!claim->held()) {
    out() << "ignoring the registration of '" << qc.shmname << "' for group '" << groupName << "', this queue is being read already" << std::endl;
    return;
  }

  // what a reader shares with the event loop is captured by value, because
  // the thread can outlive the entry of its connection (see RetiredReaders)
  const auto connected = reg.connected;
  const auto done      = std::make_shared<std::atomic<bool>>(false);
  const int  wake      = retired.wake[1];
  const auto finished  = [claim, done, wake]() {
    claim->release();
    *done = true;
    wakeForRetiredReaders(wake);
  };

  std::function<void()> readQueue;
  switch (m.t) {
  case RunMode::local: {
    auto d = instantiateDir(groupName, m.dir);
    readQueue = [=]() {
      runQueueSession(groupName, qc, wp, *connected, [&](const hobbes::storage::QueueConnection& sqc) {
        StatFile::instance().tryLog(ReaderRegistration{hobbes::now(), sessionHash, writerId, hobbes::storage::thisProcThread(), sqc.shmname, groupName});
        recordLocalData(sg, sqc, d, wp, *connected);
      });
    };
    break;
  }
  case RunMode::batchsend: {
    auto d = instantiateDir(groupName, m.dir);
    readQueue = [=]() {
      runQueueSession(groupName, qc, wp, *connected, [&](const hobbes::storage::QueueConnection& sqc) {
        const hobbes::storage::ProcThread pt = hobbes::storage::thisProcThread();
        StatFile::instance().tryLog(ReaderRegistration{hobbes::now(), sessionHash, writerId, pt, sqc.shmname, groupName});
        pushLocalData(sqc, sessionHash, groupName, ensureDirExists(d), makeSessionDir(d, pt), pt, wp, m, *connected);
      });
    };
    break;
  }
  default:
    // (nothing reads queues in this mode)
    return;
  }

  // (runQueueSession lets go of the queue from here on, if the thread starts.
  // Room is made for the thread first: nothing may throw once it has started)
  reg.readers.reserve(reg.readers.size() + 1);
  reg.readers.push_back({qc.shmname, done, std::thread([readQueue, finished]() {
    readQueue();
    finished();
  })});
  unread->disown();
}

// close a connection: the handler goes before the descriptor, since the number
// can be reused the moment it is closed. The per-connection reg[c] entry (read
// state and reader threads) is cleaned up and erased separately by the caller.
void closeGroupHostConn(int c) {
  hobbes::unregisterEventHandler(c);
  close(c);
}

enum class HostRead { Complete, Pending, Closed };

// append what is available toward 'target' total bytes in 'buf', without
// blocking; Complete once buf holds target bytes, Pending if it would block
// (buf keeps the partial field for next time), Closed on EOF or error. Both
// fields are tiny (<= 17 bytes), so the read lands in a small stack scratch and
// is appended, rather than growing and shrinking buf on every wake-up.
HostRead readGroupHostField(int c, std::string& buf, size_t target) {
  while (buf.size() < target) {
    char tmp[1 + sizeof(hobbes::storage::ProcThread)];
    size_t need = target - buf.size();
    ssize_t r = recv(c, tmp, need, MSG_DONTWAIT);
    if (r > 0) {
      buf.append(tmp, static_cast<size_t>(r));
    } else if (r == 0) {
      return HostRead::Closed;
    } else if (errno == EINTR) {
      continue;
    } else if (errno == EAGAIN || errno == EWOULDBLOCK) {
      return HostRead::Pending;
    } else {
      return HostRead::Closed;
    }
  }
  return HostRead::Complete;
}

// tear a connection down and drop its reg entry. cleanup() tells this
// connection's reader threads to finish, which recordLocalData/pushLocalData
// notice at their poll of 'connected' once they have nothing left to read, and
// hands them to 'retired' without waiting for that here. The readers hold
// their own reference to 'connected', so reg[c] can be erased under them, and
// the event loop is not held for a time that a producer decides.
void teardownGroupHostConn(int c, GroupConnections& reg, RetiredReaders& retired) {
  closeGroupHostConn(c);
  auto it = reg.find(c);
  if (it != reg.end()) {
    cleanup(it->second, retired);
    reg.erase(it);
  }
}

// one handler serves a group-host connection for its whole life. It reads the
// version word once, then a run of registration messages, none of it blocking:
// a partial field waits in that connection's reg[c].buf and the event loop
// calls back when more arrives, so no one connection can hold up the others.
void evalGroupHostConnection(SessionGroup* sg, const size_t sessionHash, const std::string& groupName, const RunMode& m, int c, GroupConnections& reg, RetiredReaders& retired) {
  static const size_t versionBytes = sizeof(uint32_t);
  static const size_t registrationBytes = 1 + sizeof(hobbes::storage::ProcThread);

  RegInfo& st = reg[c];

  try {
    if (!st.versioned) {
      HostRead step = readGroupHostField(c, st.buf, versionBytes);
      if (step == HostRead::Pending) {
        return;
      }
      if (step == HostRead::Closed) {
        teardownGroupHostConn(c, reg, retired);
        return;
      }

      uint32_t version = 0;
      std::memcpy(&version, st.buf.data(), sizeof(version));
      st.buf.clear();
      if (version != HSTORE_VERSION) {
        out() << "disconnected client for '" << groupName << "' due to version mismatch (expected " << HSTORE_VERSION << " but got " << version << ")" << std::endl;
        teardownGroupHostConn(c, reg, retired);
        return;
      }
      st.versioned = true;
    }

    // read one whole registration message, then return. Processing it does
    // filesystem work and spawns a reader thread, so a single registration is
    // handled per wake-up rather than looping over every one already buffered:
    // the loop is level triggered, so a client that sent several at once has
    // its next registration read on the following wake-up, interleaved with
    // every other connection's events instead of monopolizing the loop.
    HostRead step = readGroupHostField(c, st.buf, registrationBytes);
    if (step == HostRead::Pending) {
      return;
    }
    if (step == HostRead::Closed) {
      teardownGroupHostConn(c, reg, retired);
      return;
    }

    const std::string hdr = st.buf;
    st.buf.clear();

    const std::string queue = hobbes::storage::sharedMemName(groupName, groupHostQueueWriter(hdr));
    if (!retired.reading(queue)) {
      registerGroupHostQueue(sg, sessionHash, groupName, m, st, retired, hdr);
    } else {
      // the reader of a connection that has closed still has this queue, so
      // it is registered when that reader has ended (reapRetiredReaders), if
      // this connection is still here then
      const auto connected = st.connected;

      // (once for a connection, however often it asks: nothing here has been
      // checked yet, and each one waiting is looked at whenever a reader ends)
      const bool waiting = std::any_of(retired.deferred.begin(), retired.deferred.end(), [&](const RetiredReaders::Deferred& d) { return d.queue == queue && d.connected == connected; });
      if (waiting) {
        return;
      }

      out() << "the registration of '" << queue << "' for group '" << groupName << "' from " << c << " waits for the reader that the queue had to finish" << std::endl;
      retired.deferred.push_back({queue, connected, [=, &m, &reg, &retired]() {
        // (the number of a connection is used again once it has closed)
        auto it = reg.find(c);
        if (it == reg.end() || it->second.connected != connected) {
          return;
        }
        try {
          registerGroupHostQueue(sg, sessionHash, groupName, m, it->second, retired, hdr);
        } catch (std::exception& ex) {
          out() << "error on connection for '" << groupName << "' from " << c << " : " << ex.what() << std::endl;
          teardownGroupHostConn(c, reg, retired);
        }
      }});
    }
  } catch (std::exception& ex) {
    out() << "error on connection for '" << groupName << "' from " << c << " : " << ex.what() << std::endl;
    teardownGroupHostConn(c, reg, retired);
  }
}

int runGroupHost(const size_t sessionHash, const std::string& groupName, const RunMode& m, GroupConnections& reg, RetiredReaders& retired) {
  return hostGroup(makeSessionGroup(m.consolidate, m.storageMode), sessionHash, groupName, m, reg, retired);
}

namespace {

// The group sockets of this thread's event loop that are not being watched,
// since accept() failed on them (see hostGroup in grouphost.H). Only sockets
// that were watched and have a handler are put here, and closeGroupHost takes
// its socket out.
//
// A timer watches them again. It is added when the first socket is put here
// and then repeats for good, as a timer can't be taken back and, on macOS,
// repeats whatever it returns.
thread_local std::vector<int> unwatchedGroupHosts;
thread_local bool             watchingGroupHostsAgain = false;
thread_local size_t           groupHostsWatchedAgainCount = 0;
thread_local bool             saidCantHoldOff = false;

void forgetUnwatchedGroupHost(int host) {
  unwatchedGroupHosts.erase(std::remove(unwatchedGroupHosts.begin(), unwatchedGroupHosts.end(), host), unwatchedGroupHosts.end());
}

bool watchGroupHostsAgain() {
  std::vector<int> hosts;
  hosts.swap(unwatchedGroupHosts);
  for (int host : hosts) {
    try {
      hobbes::setEventReadInterest(host, true);
      ++groupHostsWatchedAgainCount;
    } catch (std::exception& ex) {
      // The socket was closed without closeGroupHost, most likely. It is not
      // tried again, which would say this at every tick.
      out() << "can't go back to accepting connections on descriptor " << host << ", which is left: " << ex.what() << std::endl;
    }
  }
  return true;
}

// Have the event loop leave a group's socket until the next tick.
//
// The interest of the loop in the socket is switched off and on where it is,
// and its handler is not unregistered and registered: that would free the
// closure that is running, and on Linux registering a descriptor that the
// loop has already is refused.
//
// The socket is left first and the timer added after, so that a timer that
// can't be added doesn't leave the loop calling the handler on every pass.
// Without a timer the socket is watched again at once, as nothing else would,
// and the wait is made here: that holds up the other handlers of the loop for
// 100ms a failure, and it is the same if the socket can't be left at all.
void holdOffGroupHost(int host, const std::string& groupName) {
  try {
    hobbes::setEventReadInterest(host, false);
    forgetUnwatchedGroupHost(host);
    unwatchedGroupHosts.push_back(host);

    if (!watchingGroupHostsAgain) {
      try {
        hobbes::addTimer(&watchGroupHostsAgain, 100);
        watchingGroupHostsAgain = true;
      } catch (std::exception&) {
        // (if it can't be watched again either, it stays for a timer that is added later)
        hobbes::setEventReadInterest(host, true);
        forgetUnwatchedGroupHost(host);
        throw;
      }
    }
  } catch (std::exception& ex) {
    if (!saidCantHoldOff) {
      saidCantHoldOff = true;
      out() << "can't leave the socket of '" << groupName << "' for a while, so everything waits instead: " << ex.what() << std::endl;
    }
    std::this_thread::sleep_for(std::chrono::milliseconds(100));
  }
}

// 'failing' is what the accept() before this one failed with, if it did (each
// group's socket has its own)
void groupHostAcceptFailed(int host, const std::string& groupName, int err, int* failing) {
  // nothing was there to take after all, or the call was interrupted: the
  // event loop says when to try again
  if (err == EINTR || err == EAGAIN || err == ECONNABORTED) {
    return;
  }

  // Anything else may last (out of descriptors, say), and a connection that
  // could not be taken is still waiting, so the loop would call back at once
  // and for as long as it did. It is said once for as long as it stays the
  // same error, however many times it is tried.
  if (*failing != err) {
    *failing = err;
    out() << "failed to accept a connection for '" << groupName << "': " << strerror(err) << " (this is tried again until it works, and said again only if the error changes)" << std::endl;
  }
  holdOffGroupHost(host, groupName);
}

}

size_t groupHostsWatchedAgain() {
  return groupHostsWatchedAgainCount;
}

void closeGroupHost(int host) {
  hobbes::unregisterEventHandler(host);
  forgetUnwatchedGroupHost(host);
  close(host);
}

int hostGroup(SessionGroup* sg, const size_t sessionHash, const std::string& groupName, const RunMode& m, GroupConnections& reg, RetiredReaders& retired, const AcceptF& acceptF) {
  const auto access = hobbes::storage::sharedMemAccess();

  // sessionHash is captured by value: it is a parameter of this function, which
  // returns before runEventLoop runs the handlers, so a reference to it would
  // dangle. groupName/m/reg/retired outlive the loop (m, reg and retired name
  // objects owned by run()), so those stay captured by reference.
  const int host = hobbes::storage::makeGroupHost(groupName, m.groupServerDir, access);

  // what the last accept() failed with, if it did (0 if not)
  const auto failing = std::make_shared<int>(0);
  hobbes::registerEventHandler(
    host,
    [sg,groupName,sessionHash,access,acceptF,failing,&m,&reg,&retired](int s) {
      int c = acceptF ? acceptF(s) : accept(s, nullptr, nullptr);
      if (c == -1) {
        // (errno is read before out(), which may change it)
        groupHostAcceptFailed(s, groupName, errno, failing.get());
      } else {
        if (*failing != 0) {
          *failing = 0;
          out() << "accepting connections for '" << groupName << "' again" << std::endl;
        }
        out() << "new connection for '" << groupName << "'" << std::endl;

        // The version word is not read here: accepting a connection says
        // nothing about the peer having sent anything yet, and reading it
        // inline would block the whole event loop on a peer that had not.
        // Seed a fresh reg entry (version still outstanding, read buffer empty)
        // and let the event loop say when there is something to read.
        try {
          const uid_t peerUid = hobbes::storage::localPeerUid(c);
          if (access == hobbes::storage::SharedMemAccess::Owner && peerUid != geteuid()) {
            throw std::runtime_error("Hstore registration requires the collector's UID");
          }
          out() << "registering client connection for '" << groupName << "' from fd " << c << std::endl;
          // reg[c] does not exist yet: teardownGroupHostConn erases the entry on
          // every disconnect and is the only other place that touches this map,
          // so operator[] default-constructs a fresh RegInfo here.
          auto& state = reg[c];
          state.peerUid = peerUid;
          state.access = access;
          *state.connected = true;
          hobbes::registerEventHandler(c, [sg, groupName, sessionHash, &m, &reg, &retired](int c) {
            evalGroupHostConnection(sg, sessionHash, groupName, m, c, reg, retired);
          });
        } catch (std::exception& ex) {
          out() << "error on connection for '" << groupName << "': " << ex.what() << std::endl;
          reg.erase(c);
          close(c);
        }
      }
    }
  );
  return host;
}

}
