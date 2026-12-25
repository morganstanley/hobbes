/*******************************
 * events : a runtime system for reactive programs
 ******************************/

#ifndef HOBBES_EVENTS_EVENTS_HPP_INCLUDED
#define HOBBES_EVENTS_EVENTS_HPP_INCLUDED

#include <cstddef>
#include <functional>
#include <string>

namespace hobbes {

// add a read event handler for a file descriptor
using eventhandler = void (*)(int, void *);

// return true to automatically repeat after an interval
using timerfunc = bool (*)();

void addTimer(timerfunc f, int millisecInterval);

void registerEventHandler(int fd, const std::function<void(int)>& fn, bool vn = false /* only used on BSD */);
void registerEventHandler(int fd, eventhandler f, void* ud, bool vn = false /* only used on BSD */);
void unregisterEventHandler(int fd);

// also call fd's registered handler while fd is writable (or stop, given false).
// The handler is the one registerEventHandler installed; it is not told which
// condition woke it, so it should simply try both its reads and its pending
// writes without blocking. Write interest is level triggered: clear it once
// there is nothing left to write, or the handler is called on every pass of the
// loop. Does nothing for a descriptor with no registered handler; throws
// std::runtime_error if the change is refused (epoll_ctl / kevent failed).
void setEventWriteInterest(int fd, bool wantWritable);

// stop calling fd's registered handler for readability (given false), or
// start again (given true, as a newly registered handler is). For a handler
// that has input it is not ready to take: the loop is level triggered, so a
// descriptor left readable and unread would otherwise call its handler on
// every pass. A failed or reset descriptor may still be reported while reads
// are paused. Does nothing for a descriptor with no registered handler; throws
// std::runtime_error if the change is refused (epoll_ctl / kevent failed).
void setEventReadInterest(int fd, bool wantReadable);
void registerInterruptHandler(const std::function<void()>& fn);

// For the handler of a listening socket: what to do when accept() fails.
//
// A connection that accept() can't take (the process is out of descriptors,
// say) stays waiting and keeps its socket readable, and the loop is level
// triggered, so the handler would be called again at once and for as long as
// that lasted: a busy core. An AcceptPause has the loop leave the socket alone
// for 100ms after such a failure and then watch it again, so the accept is
// tried about ten times a second with the rest of the loop served meanwhile.
//
// Make one for each listening socket, on the thread whose event loop has its
// handler, and keep it for as long as the handler (capture a shared_ptr to it,
// say). In the handler:
//
//   int c = accept(s, nullptr, nullptr);
//   if (c == -1) { pause->failed(errno); return; }
//   pause->accepted();
//
// 'failed' returns at once, with the socket still watched, for an error that
// says nothing about the next connection: EINTR, EAGAIN/EWOULDBLOCK,
// ECONNABORTED, and the errors of a connection that failed while it waited
// to be accepted, which accept() reports in its place (ENETDOWN, EPROTO,
// ENOPROTOOPT, EHOSTDOWN, ENONET, EHOSTUNREACH, EOPNOTSUPP, ENETUNREACH: see
// accept(2) on Linux). Every other error has the socket left, EMFILE, ENFILE,
// ENOBUFS and ENOMEM among them. Neither function throws.
//
// Nothing has to be done when the listener goes away: unregisterEventHandler
// forgets a socket that was left. Unregister a listener before its socket is
// closed, and before its descriptor is registered again: a socket that was
// left and is registered again without that, while still open, is not
// watched (Linux refuses to register it at all). If it was closed without
// being unregistered, it is forgotten when its number is registered again.
//
// The socket is watched again by a timer of the thread's event loop. There
// is one such timer for a thread, started by the first socket that is left
// and watching all of them again 100ms later, so a socket that is left while
// another already is waits for less than 100ms that time. (On Linux,
// runEventLoop with a duration runs no timers: a socket left during one is
// watched again by the next stepEventLoop, or runEventLoop without a
// duration.)
//
// The owner is told what happens through the function it gives, so that it
// can say so in its own way:
//   Failing        - accept() failed, for the first time or with another error
//                    than the time before ('why' is the error's text). It is
//                    not told again while the same error repeats.
//   AcceptingAgain - accept() worked after it had been failing.
//   CantWatchAgain - the socket could not be watched again when its time came
//                    (it was closed without being unregistered, most likely).
//                    It is not tried again. 'why' says what was refused.
//   CantPause      - the socket could not be left, or no timer could be made
//                    to come back to it, so it stays watched and the thread
//                    slept for 100ms instead: nothing else on this loop was
//                    served for that long. 'why' says what was refused.
enum class AcceptPauseEvent { Failing, AcceptingAgain, CantWatchAgain, CantPause };
using AcceptPauseReport = std::function<void(AcceptPauseEvent, const std::string& why)>;

class AcceptPause {
public:
  AcceptPause(int listener, const AcceptPauseReport& report);

  void accepted();      // accept() returned a connection
  void failed(int err); // accept() returned -1, with errno 'err'
private:
  int               listener;
  AcceptPauseReport report;
  int               failing = 0; // what the accept() before this one failed with, if it did
};

// A report that writes one line to std::cerr for each event, and CantPause
// once only. 'listener' says which socket, e.g. "the HTTP listener on
// descriptor 7": the library's listeners name theirs by its descriptor, which
// is what installHTTPD and installNetREPL returned and is there for every
// kind of listener (one on a socket file has no port, and one asked for port
// 0 was not told which it got).
AcceptPauseReport reportAcceptPauseToStderr(const std::string& listener);

// accept(s, nullptr, nullptr), for a listener that uses an AcceptPause
int acceptConnection(int s);

// For tests only, and for the whole process: have acceptConnection call 'f'
// and not accept(), so that accepting can fail without descriptors being
// used up; and have the lines of reportAcceptPauseToStderr given to 'f' and
// not written to std::cerr. Each takes null to put back what the library
// does, and returns what was set before.
using AcceptConnectionFn = int (*)(int);
AcceptConnectionFn setAcceptConnection(AcceptConnectionFn f);
using AcceptPauseLineFn = void (*)(const std::string& line);
AcceptPauseLineFn setAcceptPauseLine(AcceptPauseLineFn f);

// how many times this thread has gone back to watching a socket that it had
// left after a failed accept() (a test counts calls of a handler against this)
size_t acceptPausesEnded();

// run a single-step or indefinite event loop
bool stepEventLoop(int timeoutMS = -1, const std::function<bool()>& stopFn = [] { return false; });
// if stopFn is user defined, a repeatable timer *MUST* be added to trigger the check on stopFn()
// hobbes::addTimer([] { return true; /* repeatable */}, myTimeout);
// hobbes::runEventLoop(myStopFn);
void runEventLoop(const std::function<bool()>& stopFn = [] { return false; });

// run the event loop for some number of microseconds
void runEventLoop(int microsecondDuration, const std::function<bool()>& stopFn = [] { return false; });

}

#endif

