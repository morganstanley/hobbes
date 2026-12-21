
#ifndef HOBBES_DB_SIGNALS_HPP_INCLUDED
#define HOBBES_DB_SIGNALS_HPP_INCLUDED

#include <hobbes/eval/cc.H>

#include <cstddef>
#include <utility>

namespace hobbes {

void initSignalsDefs(FieldVerifier*,cc&);

// which of a thread's watched files, [first, second) of 'watchCount', have to
// be checked for an event read from its queue of file change events?
//   wd         - the watch that the event names (inotify: -1 when it names none)
//   overflowed - the queue was full and events were dropped (inotify: IN_Q_OVERFLOW)
//   removed    - the event says that the watch has been removed (inotify: IN_IGNORED)
// (exposed so that this can be tested without a queue that has overflowed)
std::pair<size_t, size_t> fileWatchesToSweep(long wd, bool overflowed, bool removed, size_t watchCount);

}

#endif

