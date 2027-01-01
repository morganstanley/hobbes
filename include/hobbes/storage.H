/*
 * storage : structured storage of application data
 *
 *   use DEFINE_STORAGE_GROUP(G, C, QoS, T) to create storage group / transaction context
 *   use DECLARE_STORAGE_GROUP(G) to forward-declare the storage group G (suitable for declaration in program headers
 *   use HSTORE(G,N,V0,V1,...) to record the data V0,V1,... with the name N in the group G
 *   use HLOG  (G,N,"text display",V0,V1,...) to record the data V0,V1,... with the name N in the group G (with the display hint "text display" to reconstruct text)
 *
 */

#ifndef HSTORE_H_INCLUDED
#define HSTORE_H_INCLUDED

#include <array>
#include <atomic>
#include <cassert>
#include <cerrno>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <functional>
#include <iostream>
#include <limits>
#include <map>
#include <mutex>
#include <optional>
#include <sstream>
#include <stdexcept>
#include <string>
#include <tuple>
#include <type_traits>
#include <vector>

#include <unistd.h>
#include <sys/types.h>
#include <sys/stat.h>
#include <sys/mman.h>
#include <sys/un.h>
#include <sys/socket.h>
#include <sys/ioctl.h>
#include <sys/time.h>
#include <netinet/in.h>
#include <netdb.h>
#include <fcntl.h>
#include <poll.h>

// types with static reflection info (for reflective structs, variants, etc)
#include "reflect.H"

namespace hobbes { namespace storage { namespace internal {

namespace spin {

#if defined(CLOCK_REALTIME)
inline long poll_tickNS() {
  timespec ts;
  if (clock_gettime(CLOCK_MONOTONIC, &ts) == 0) {
    return ts.tv_sec * 1000000000L + ts.tv_nsec;
  } else {
    return 0;
  }
}
#else
inline long poll_tickNS() {
  struct timeval t;
  if (gettimeofday(&t, 0) == 0) {
    return ((t.tv_sec*1000000)+t.tv_usec)*1000;
  } else {
    return 0;
  }
}
#endif

static inline void wakeN(volatile uint32_t*, int) {
  // assume the waiter is polling, nothing to do
}

} // namespace spin
}}} // namespace hobbes { namespace storage { namespace internal

// a few things have to be OS-specific here
//  * available waiting strategy in shared memory
//  * default waiting strategy
#if defined(__APPLE__) && defined(__MACH__)
// macOS doesn't support this flag to mmap so we can just 0 it out
#ifndef MAP_POPULATE
#define MAP_POPULATE 0
#endif

namespace hobbes { namespace storage { namespace internal {

namespace spin {

static inline void waitForUpdate(volatile uint32_t* p, int eqV) {
  while (true) {
    for (size_t c = 0; c < 4096; ++c) {
      if (*p != eqV) {
        return;
      }
    }
    usleep(500);
  }
}
static inline void waitForUpdate(volatile uint32_t* p, int eqV, size_t timeoutNS, const std::function<void()>& timeoutF) {
  if (timeoutNS == 0) {
    waitForUpdate(p, eqV);
    return;
  }

  long t0 = poll_tickNS();

  while (true) {
    for (size_t c = 0; c < 4096; ++c) {
      if (*p != eqV) {
        return;
      }
    }

    long t1 = poll_tickNS();
    if ((t1-t0) >= timeoutNS) {
      timeoutF();
      t0 = t1;
    }
    usleep(500);
  }
}

} // namespace spin

namespace platform = spin;

}}} // namespace hobbes { namespace storage { namespace internal

#else

#include <linux/futex.h>
#include <sys/syscall.h>

namespace hobbes { namespace storage { namespace internal {

namespace spin {

static inline void waitForUpdate(volatile uint32_t* p, int eqV) {
  while (true) {
    for (size_t c = 0; c < 4096; ++c) {
      if (*p != uint32_t(eqV)) {
        return;
      }
    }
  }
}
static inline void waitForUpdate(volatile uint32_t* p, int eqV, size_t timeoutNS, const std::function<void()>& timeoutF) {
  if (timeoutNS == 0) {
    waitForUpdate(p, eqV);
    return;
  }

  long t0 = poll_tickNS();

  while (true) {
    for (size_t c = 0; c < 4096; ++c) {
      if (*p != uint32_t(eqV)) {
        return;
      }
    }

    long t1 = poll_tickNS();
    if ((t1-t0) >= long(timeoutNS)) {
      timeoutF();
      t0 = t1;
    }
  }
}
} // namespace spin

namespace futex {

static inline long sys_futex(volatile uint32_t* p, int op, int v, struct timespec* timeout, void* p2, int v2) {
  return syscall(SYS_futex, p, op, v, timeout, p2, v2);
}
static inline void waitForUpdate(volatile uint32_t* p, int eqV) {
  sys_futex(p, FUTEX_WAIT, eqV, nullptr, nullptr, 0);
}
static inline void waitForUpdate(volatile uint32_t* p, int eqV, size_t timeoutNS, const std::function<void()>& timeoutF) {
  if (timeoutNS == 0) {
    waitForUpdate(p, eqV);
    return;
  }

  struct timespec ts;
  ts.tv_sec  = timeoutNS / 1000000000L;
  ts.tv_nsec = timeoutNS % 1000000000L;

  bool c = true;
  while (c) {
    int r = sys_futex(p, FUTEX_WAIT, eqV, &ts, nullptr, 0);
        c = r < 0 && errno == ETIMEDOUT;

    if (c) {
      timeoutF();
    }
  }
}
static inline void wakeN(volatile uint32_t* p, int c) {
  sys_futex(p, FUTEX_WAKE, c, nullptr, nullptr, 0);
}

} // namespace futex

namespace platform = futex;

}}} // namespace hobbes { namespace storage { namespace internal
#endif

namespace hobbes { namespace storage {

using WaitFn = void (*)(volatile uint32_t *, int, size_t, const std::function<void ()> &);
using WakeFn = void (*)(volatile uint32_t *, int);

enum WaitPolicy {
  Platform = 0,
  Spin,
};

static inline WaitFn waitFn(const WaitPolicy s) {
  switch (s) {
    case Spin: return &internal::spin::waitForUpdate;
    case Platform:
    default: return &internal::platform::waitForUpdate;
  }
}

static inline WakeFn wakeFn(const WaitPolicy s) {
  switch (s) {
    case Spin: return &internal::spin::wakeN;
    case Platform:
    default: return &internal::platform::wakeN;
  }
}

}}

namespace hobbes { namespace storage {

#define HSTORE_VERSION static_cast<uint32_t>(0x00020000)

using bytes = std::vector<uint8_t>;

// write transactions into shared memory
#define PRIV_HSTORE_LIKELY(x)   __builtin_expect((x),1)
#define PRIV_HSTORE_UNLIKELY(x) __builtin_expect((x),0)

template <typename T>
  T align(T x, T m) {
    if (m == 0 || (x % m) == 0) {
      return x;
    } else {
      return (1 + (x / m)) * m;
    }
  }

#define PRIV_HSTORE_SPIN_MIN 512
#define PRIV_HSTORE_SPIN_MAX 524288

static inline unsigned spin(unsigned count) {
  for (volatile unsigned i = 0; i != count; ++i);
  return (count << 1);
}

#if defined(__aarch64__)
//https://docs.huihoo.com/doxygen/linux/kernel/3.7/arch_2arm64_2include_2asm_2cmpxchg_8h_source.html
#define uxchg(ptr,x) \
        __xchg((x),(ptr),sizeof(*(ptr))) 

static inline void __xchg(volatile unsigned long x, volatile void *ptr, std::size_t size)
{
    unsigned long ret, tmp;

    switch (size) {
    case 1:
        asm volatile("//    __xchg1\n"
        "1: ldaxrb  %w0, [%3]\n"
        "   stlxrb  %w1, %w2, [%3]\n"
        "   cbnz    %w1, 1b\n"
            : "=&r" (ret), "=&r" (tmp)
            : "r" (x), "r" (ptr)
            : "memory", "cc");
        break;
    case 2:
        asm volatile("//    __xchg2\n"
        "1: ldaxrh  %w0, [%3]\n"
        "   stlxrh  %w1, %w2, [%3]\n"
        "   cbnz    %w1, 1b\n"
            : "=&r" (ret), "=&r" (tmp)
            : "r" (x), "r" (ptr)
            : "memory", "cc");
        break;
    case 4:
        asm volatile("//    __xchg4\n"
        "1: ldaxr   %w0, [%3]\n"
        "   stlxr   %w1, %w2, [%3]\n"
        "   cbnz    %w1, 1b\n"
            : "=&r" (ret), "=&r" (tmp)
            : "r" (x), "r" (ptr)
            : "memory", "cc");
        break;
    case 8:
        asm volatile("//    __xchg8\n"
        "1: ldaxr   %0, [%3]\n"
        "   stlxr   %w1, %2, [%3]\n"
        "   cbnz    %w1, 1b\n"
            : "=&r" (ret), "=&r" (tmp)
            : "r" (x), "r" (ptr)
            : "memory", "cc");
        break;
    default:
        assert(0);
    }
}
#else
static inline void uxchg(volatile uint32_t* px, uint32_t nx) {
  __asm__ __volatile__(
    "xchgl %0,%1"
    :"=r" (nx)
    :"m" (*px), "0" (nx)
    :"memory"
  );
}
#endif

#define xchg __sync_lock_test_and_set

// define a local socket for registering new storage queues
inline void mqwrite(int fd, const uint8_t* x, size_t len) {
  size_t i = 0;
  while (i < len) {
    ssize_t c = write(fd, x + i, len - i);
    if (c < 0) {
      if (errno != EINTR) {
        throw std::runtime_error("Couldn't write to socket: " + std::string(strerror(errno)));
      }
    } else if (c == 0) {
      throw std::runtime_error("Couldn't write to socket: no progress after " + std::to_string(i) + " of " + std::to_string(len) + " bytes");
    } else {
      i += static_cast<size_t>(c);
    }
  }
}

// read exactly len bytes from a blocking descriptor into x, or throw
//
// Returns only once all len bytes have been read, however many read() calls
// that takes. Throws std::runtime_error if the stream ends first (read()
// returning 0: the peer has closed, and no later read will make progress, so
// this fails rather than looping on it) or if read() fails for any reason
// other than EINTR; that includes EAGAIN, so fd must not be non-blocking. In
// either case the bytes already read are in x but their count is not returned
// (the end of stream message mentions it; nothing else does).
// A read interrupted by a signal (-1 with EINTR) has read nothing and is
// retried; its -1 must not be added to the count.
//
// Nothing in this library or its tools calls this: registration messages are
// only ever written here (mqwrite), and hog reads them with its own
// non-blocking reader. It is kept for applications that include this header.
inline void mqread(int fd, uint8_t* x, size_t len) {
  size_t i = 0;
  while (i < len) {
    ssize_t ret = read(fd, x + i, len - i);
    if (ret < 0) {
      if (errno != EINTR) {
        throw std::runtime_error("Couldn't read from socket: " + std::string(strerror(errno)));
      }
    } else if (ret == 0) {
      throw std::runtime_error("Couldn't read from socket: connection closed after " + std::to_string(i) + " of " + std::to_string(len) + " bytes");
    } else {
      i += static_cast<size_t>(ret);
    }
  }
}

inline uid_t localPeerUid(int fd) {
#if defined(__linux__)
  struct ucred cred{};
  socklen_t size = sizeof(cred);
  if (getsockopt(fd, SOL_SOCKET, SO_PEERCRED, &cred, &size) != 0 || size != sizeof(cred)) {
    throw std::runtime_error("Unable to get hstore peer credentials");
  }
  return cred.uid;
#elif defined(__APPLE__)
  uid_t uid;
  gid_t gid;
  if (getpeereid(fd, &uid, &gid) != 0) {
    throw std::runtime_error("Unable to get hstore peer credentials");
  }
  return uid;
#else
  throw std::runtime_error("Hstore peer credentials are unavailable on this platform");
#endif
}

inline sockaddr_un groupSocketAddress(const std::string& fileName) {
  sockaddr_un addr{};
  if (fileName.size() >= sizeof(addr.sun_path)) {
    throw std::runtime_error("Domain socket pathname too long: " + fileName);
  }
  addr.sun_family = AF_UNIX;
  memcpy(addr.sun_path, fileName.c_str(), fileName.size() + 1);
  return addr;
}

inline int mqconnect(const std::string& fileName, std::optional<uid_t> expectedUid = std::nullopt) {
  auto addr = groupSocketAddress(fileName);
  int r = socket(AF_UNIX, SOCK_STREAM, 0);
  if (r == -1) {
    throw std::runtime_error("Unable to allocate socket: " + std::string(strerror(errno)));
  }

  try {
    if (connect(r, reinterpret_cast<sockaddr*>(&addr), sizeof(addr)) == -1) {
      throw std::runtime_error("Unable to connect socket: " + std::string(strerror(errno)));
    }
    if (expectedUid && localPeerUid(r) != *expectedUid) {
      throw std::runtime_error("Hstore socket peer does not own its directory");
    }
    auto version = HSTORE_VERSION;
    mqwrite(r, reinterpret_cast<const uint8_t*>(&version), sizeof(version));
    return r;
  } catch (...) {
    close(r);
    throw;
  }
}

inline int mqlisten(const std::string& fileName, mode_t mode = 0600, std::optional<gid_t> group = std::nullopt) {
  auto addr = groupSocketAddress(fileName);
  struct stat oldSocket;
  if (lstat(fileName.c_str(), &oldSocket) == 0) {
    if (!S_ISSOCK(oldSocket.st_mode) || oldSocket.st_uid != geteuid() || unlink(fileName.c_str()) != 0) {
      throw std::runtime_error("Unable to replace hstore socket: " + fileName);
    }
  } else if (errno != ENOENT) {
    throw std::runtime_error("Unable to inspect hstore socket: " + fileName + " (" + strerror(errno) + ")");
  }

  int s = socket(AF_UNIX, SOCK_STREAM, 0);
  if (s == -1) {
    throw std::runtime_error("Unable to allocate socket: " + std::string(strerror(errno)));
  }

  if (bind(s, reinterpret_cast<sockaddr*>(&addr), sizeof(addr)) == -1) {
    std::string emsg = "Unable to bind domain socket: " + fileName + " (" + strerror(errno) + ")";
    close(s);
    throw std::runtime_error(emsg);
  }

  if ((group && chown(fileName.c_str(), static_cast<uid_t>(-1), *group) != 0) ||
      chmod(fileName.c_str(), mode) != 0 || listen(s, SOMAXCONN) != 0) {
    std::string emsg = "Unable to set up domain socket: " + fileName + " (" + strerror(errno) + ")";
    close(s);
    unlink(fileName.c_str());
    throw std::runtime_error(emsg);
  }
  return s;
}

inline std::string defaultStoreDir() {
  const char* td = nullptr;
  if ((td = ::getenv("HOBBES_STORE_DIR")) != nullptr) {
    if (*td != '\0') {
      return std::string(td);
    }
  }
  if ((td = ::getenv("TMPDIR")) != nullptr) {
    if (::strlen(td) > 0 && ::access(td, W_OK) == 0) {
      return std::string(td);
    }
  }
  if ((td = ::getenv("TMP")) != nullptr) {
    if (::strlen(td) > 0 && ::access(td, W_OK) == 0) {
      return std::string(td);
    }
  }
  if (::access("/var/tmp", W_OK) == 0) {
    return "/var/tmp";
  }
  return "/tmp";
}

// Select how the producer and hog share the socket and its queue. Group
// access is explicit; the environment selects both ends of the registration.
enum class SharedMemAccess { Owner, Group };

inline SharedMemAccess sharedMemAccess() {
  const char* v = ::getenv("HOBBES_STORE_SHM_ACCESS");
  if (v == nullptr || *v == '\0' || ::strcmp(v, "owner") == 0) {
    return SharedMemAccess::Owner;
  }
  if (::strcmp(v, "group") == 0) {
    return SharedMemAccess::Group;
  }
  // a value we do not know is not a reason to guess at a wider mode
  throw std::runtime_error("HOBBES_STORE_SHM_ACCESS must be 'owner' or 'group', not '" + std::string(v) + "'");
}

inline mode_t sharedMemMode(SharedMemAccess a) {
  const mode_t owner = S_IRUSR | S_IWUSR;
  return a == SharedMemAccess::Group ? (owner | S_IRGRP | S_IWGRP) : owner;
}

// In owner mode both ends use the same UID-specific directory. In group
// mode the operator supplies a directory owned by hog and traversable by the
// producer group, including on platforms that ignore socket inode modes.
inline std::string groupHostPath(const std::string& groupName, const std::string& base,
                                 SharedMemAccess access, bool listening, struct stat& dirInfo) {
  if (groupName.find('/') != std::string::npos) {
    throw std::runtime_error("Hstore group name cannot contain '/'");
  }

  const bool ownerOnly = access == SharedMemAccess::Owner;
  if (ownerOnly) {
    struct stat baseInfo;
    if (stat(base.c_str(), &baseInfo) != 0 || !S_ISDIR(baseInfo.st_mode) ||
        (baseInfo.st_uid != 0 && baseInfo.st_uid != geteuid()) ||
        ((baseInfo.st_mode & (S_IWGRP | S_IWOTH)) != 0 && (baseInfo.st_mode & S_ISVTX) == 0)) {
      throw std::runtime_error("Hstore socket base must be owned by the service or root, with sticky bit if shared: " + base);
    }
  }
  const std::string dir = ownerOnly ? base + "/hobbes-" + std::to_string(geteuid()) : base;
  bool created = false;
  if (ownerOnly && listening) {
    created = mkdir(dir.c_str(), 0700) == 0;
    if (!created && errno != EEXIST) {
      throw std::runtime_error("Unable to create hstore directory: " + dir + " (" + strerror(errno) + ")");
    }
  }
  if (lstat(dir.c_str(), &dirInfo) != 0 || !S_ISDIR(dirInfo.st_mode)) {
    throw std::runtime_error("Hstore socket directory is unavailable: " + dir);
  }
  if ((ownerOnly || listening) && dirInfo.st_uid != geteuid()) {
    throw std::runtime_error("Hstore socket directory belongs to another account: " + dir);
  }
  if (created && (dirInfo.st_mode & 07777) != 0700) {
    if (chmod(dir.c_str(), 0700) != 0) {
      const std::string message = "Unable to set hstore directory permissions: " + dir + " (" + strerror(errno) + ")";
      rmdir(dir.c_str());
      throw std::runtime_error(message);
    }
    dirInfo.st_mode = (dirInfo.st_mode & ~07777) | 0700;
  }
  const bool validMode = ownerOnly ? (dirInfo.st_mode & 07777) == 0700 :
    (dirInfo.st_mode & (S_IXGRP | S_IWGRP | S_IRWXO)) == S_IXGRP;
  if (!validMode) {
    throw std::runtime_error("Hstore socket directory must be 0700 in owner mode or group-traversable "
                             "without group write or other access in group mode: " + dir);
  }
  return dir + "/hstore." + groupName + ".sk";
}

inline int connectGroupHost(const std::string& groupName, const std::string& sdir = defaultStoreDir(),
                            SharedMemAccess access = sharedMemAccess()) {
  try {
    struct stat dirInfo;
    auto path = groupHostPath(groupName, sdir, access, false, dirInfo);
    return mqconnect(path, dirInfo.st_uid);
  } catch (const std::exception& e) {
    throw std::runtime_error("Failed to connect to log consumer for group '" + groupName + "': " + e.what());
  }
}

inline int makeGroupHost(const std::string& groupName, const std::string& sdir = defaultStoreDir(),
                         SharedMemAccess access = sharedMemAccess()) {
  try {
    struct stat dirInfo;
    auto path = groupHostPath(groupName, sdir, access, true, dirInfo);
    // (two calls, and not one that is given a group or none: GCC warns that the value of an
    //  optional that has none may be used uninitialized, where it can see which this is)
    if (access == SharedMemAccess::Group) {
      return mqlisten(path, sharedMemMode(access), dirInfo.st_gid);
    }
    return mqlisten(path, sharedMemMode(access));
  } catch (const std::exception& e) {
    throw std::runtime_error("Failed to listen for log connections for group '" + groupName + "': " + e.what());
  }
}

// identify this process/thread
using ProcThread = std::pair<uint64_t, uint64_t>;

inline ProcThread thisProcThread() {
  ProcThread r;
  r.first = static_cast<uint64_t>(getpid());
#if defined(__APPLE__) && defined(__MACH__)
  pthread_threadid_np(0, &r.second);
#else
  r.second = static_cast<uint64_t>(syscall(SYS_gettid));
#endif
  return r;
}

// derive a name for a shared memory region with this group name in this thread/process
inline std::string sharedMemName(const std::string& groupName, const ProcThread& pt) {
  std::ostringstream ss;
  ss << "/" << groupName << "." << pt.first << "." << pt.second;
  return ss.str();
}
inline std::string sharedMemName(const std::string& groupName) {
  return sharedMemName(groupName, thisProcThread());
}

// register the allocation of a shared memory region with this group name in this thread/process
inline void registerSHMAlloc(int* mqserver, const char* groupName, const WaitPolicy wp, bool reconnect = false, ProcThread pt = thisProcThread()) {
  if (*mqserver < 0) {
    *mqserver = connectGroupHost(groupName);
  }

  uint8_t msg[1+sizeof(ProcThread)] = {0};
  uint8_t& cmd = msg[0];
  cmd |= reconnect ? 1 : 0;
  cmd |= static_cast<uint8_t>(wp) << 1;
  memcpy(msg+1, &pt, sizeof(ProcThread));
  mqwrite(*mqserver, msg, sizeof(msg));
}

inline void reconnectSHM(int* mqserver, const char* groupName, const WaitPolicy wp, const std::vector<ProcThread>& pts) {
  // has the other side disconnected?
  if (*mqserver >= 0) {
    // (poll, not select: a descriptor numbered FD_SETSIZE or more does not fit
    // an fd_set, and FD_SET of one writes outside it; and without waiting)
    pollfd rd = {*mqserver, POLLIN, 0};

    auto sr = poll(&rd, 1, 0);
    if (sr == 1) {
      char b=0;
      if (recv(*mqserver, &b, 1, MSG_PEEK) == 0) {
        close(*mqserver);
        *mqserver = -1;
      }
    }
  }

  // if we're in a disconnected state, try to reconnect and re-register all buffers
  if (*mqserver < 0) {
    try {
      for (const auto& pt : pts) {
        registerSHMAlloc(mqserver, groupName, wp, true, pt);
      }
    } catch (std::exception& ex) {
    }
  }
}

// between queue readers and writers, there are only three states of concern:
//   0: both reader and writer are making progress
//   1: the reader is blocked waiting for new values (empty queue)
//   2: the writer is blocked waiting for the reader to catch up (full queue)
#define PRIV_HSTORE_STATE_UNBLOCKED      0
#define PRIV_HSTORE_STATE_READER_WAITING 1
#define PRIV_HSTORE_STATE_WRITER_WAITING 2

struct pqueue_config {
  pqueue_config() :
    valuesz(0), count(0), wstate(nullptr), readerIndex(nullptr), writerIndex(nullptr), data(nullptr) {
  }
  
  pqueue_config(size_t valuesz, size_t count, uint32_t* wstate, uint32_t* ri, uint32_t* wi, uint8_t* data) :
    valuesz(valuesz), count(count), wstate(wstate), readerIndex(ri), writerIndex(wi), data(data)
  {
  }

  size_t             valuesz;     // how large is one "value" or queue element?
  size_t             count;       // how many "values" (of size 'valuesz') are there indexable from 'data'?
  volatile uint32_t* wstate;      // inter-process wait state : 0=no waiting, 1=reader waiting, 2=writer waiting
  volatile uint32_t* readerIndex; // where is the reader in the data sequence?
  volatile uint32_t* writerIndex; // where is the writer in the data sequence?
  uint8_t*           data;        // the actual queue data
};

// make a shared memory segment that did not exist, for the accounts that
// 'access' names and nobody else, or throw.
//
// This never opens a segment that is already there (O_EXCL). One that exists
// belongs to somebody else, who can resize it and has given it whatever mode
// they liked; a producer that opened it would log into memory that another
// account owns.
inline int createSharedMem(const std::string& shmname, SharedMemAccess access) {
  const mode_t mode = sharedMemMode(access);

  int shfd = shm_open(shmname.c_str(), O_RDWR | O_CREAT | O_EXCL, mode);
  if (shfd == -1) {
    if (errno == EEXIST) {
      throw std::runtime_error("Failed to allocate shared memory for '" + shmname + "': a segment of that name already exists (does it belong to another account?)");
    }
    throw std::runtime_error("Failed to allocate shared memory for '" + shmname + "': " + strerror(errno));
  }

  // the umask may have taken bits away (it never adds any): put them back,
  // and do not go on with a segment whose mode is not the one asked for
  struct stat sb;
  bool exact = fstat(shfd, &sb) == 0 && (sb.st_mode & 07777) == mode;
  if (!exact) {
    exact = fchmod(shfd, mode) == 0 && fstat(shfd, &sb) == 0 && (sb.st_mode & 07777) == mode;
  }
  if (!exact) {
    close(shfd);
    shm_unlink(shmname.c_str());
    throw std::runtime_error("Failed to set the mode of shared memory for '" + shmname + "'");
  }
  return shfd;
}

// shared memory queue data
struct ShQueueHeader {
  uint32_t ready;  // set to 1 when the queue has been fully constructed and is ready to read
  size_t   valsz;  // the size of a single "queue value"
  size_t   count;  // the number of queue values defined in the queue
  size_t   metasz; // the size of the following meta-data section
};

struct ShQueueData {
  uint32_t wstate;
  uint32_t ri;
  uint32_t wi;
  uint32_t midtxn; // set by the reader: is the next value to read the continuation of a transaction that it has started to read?
};

inline size_t checkedQueueAdd(size_t lhs, size_t rhs) {
  if (rhs > std::numeric_limits<size_t>::max() - lhs) {
    throw std::runtime_error("Shared memory queue layout overflows size_t");
  }
  return lhs + rhs;
}

inline size_t checkedQueueMul(size_t lhs, size_t rhs) {
  if (lhs != 0 && rhs > std::numeric_limits<size_t>::max() / lhs) {
    throw std::runtime_error("Shared memory queue layout overflows size_t");
  }
  return lhs * rhs;
}

inline size_t checkedQueueAlign(size_t value, size_t alignment) {
  if (alignment == 0) {
    throw std::runtime_error("Invalid shared memory page size");
  }
  const size_t remainder = value % alignment;
  return remainder == 0 ? value : checkedQueueAdd(value, alignment - remainder);
}

// write data into shared memory
class writer {
private:
  std::string   shmname;
  int           shmfd;
  pqueue_config cfg;
  WaitFn        waitFn;
  WakeFn        wakeFn;

  // the writer's own copy of its position in the queue. Only the writer ever
  // advances the write index, so it is kept here and published to the segment
  // on push rather than re-read from the wi word each time. That word lives in
  // the shared mapping, which the peer -- and any other account the segment's
  // mode lets in -- can overwrite with any value; deriving the
  // memcpy target from it let a poisoned wi steer the producer's own write far
  // outside the queue (STRFR-434014). A private copy the peer cannot reach is
  // the reader-side index check's counterpart for the producer.
  uint32_t wpos = 0;

  inline volatile uint32_t* waitState()                     const { return this->cfg.wstate; }
  inline volatile uint32_t* readIndex()                     const { return this->cfg.readerIndex; }
  inline volatile uint32_t* writeIndex()                    const { return this->cfg.writerIndex; }
  // the read index is only compared with the write position, to tell whether
  // the queue is full. One past the end of the queue never equals it, so a full
  // queue looked like it had room and values not yet read were written over.
  // So it is loaded once, and held to the queue before it is compared
  inline uint32_t           checkedReadIndex()              const {
    const uint32_t ri = *readIndex();
    if (PRIV_HSTORE_UNLIKELY(ri >= this->cfg.count)) {
      throw std::runtime_error("queue read index " + std::to_string(ri) + " out of range for a queue of " + std::to_string(this->cfg.count) + " values");
    }
    return ri;
  }
  // even though wpos is now the source of the index, a raw index still gets a
  // bounds check before it sizes a pointer -- matching the reader and guarding
  // against a future path handing value() an out-of-range index
  inline uint8_t*           value(size_t i)                 const {
    if (PRIV_HSTORE_UNLIKELY(i >= this->cfg.count)) {
      throw std::runtime_error("queue index " + std::to_string(i) + " out of range for a queue of " + std::to_string(this->cfg.count) + " values");
    }
    return this->cfg.data + (i*this->cfg.valuesz);
  }
  inline uint32_t           advance(uint32_t i)             const { return (i + 1) % this->cfg.count; }
public:
  writer(const bytes& meta, const std::string& shmname, size_t qvalsz, size_t count, const WaitPolicy wp, const SharedMemAccess access = sharedMemAccess()) : waitFn(hobbes::storage::waitFn(wp)), wakeFn(hobbes::storage::wakeFn(wp)) {
    // the shared indexes are 32-bit, so a larger count cannot be addressed
    //
    // a queue that is full has one value that isn't in use (equal indexes mean
    // that it's empty), so a queue of one value would never have room for it
    if (qvalsz == 0 || count < 2 || count > std::numeric_limits<uint32_t>::max()) {
      throw std::runtime_error("Shared memory queue values and count are invalid for '" + shmname + "'");
    }

    // sections of shared memory should be aligned to page boundaries
    long pagesz = sysconf(_SC_PAGESIZE);
    if (pagesz <= 0) {
      throw std::runtime_error("Failed to query system page size for '" + shmname + "': " + strerror(errno));
    }

    // our meta-data section comes first up to the first page boundary
    // then our data section comes next
    const size_t pageSize = static_cast<size_t>(pagesz);
    const size_t metaLen = checkedQueueAlign(checkedQueueAdd(sizeof(ShQueueHeader), meta.size()), pageSize);
    const size_t dataLen = checkedQueueAlign(checkedQueueAdd(sizeof(ShQueueData), checkedQueueMul(qvalsz, count)), pageSize);
    const size_t memLen  = checkedQueueAdd(metaLen, dataLen);
    if (static_cast<uintmax_t>(memLen) > static_cast<uintmax_t>(std::numeric_limits<off_t>::max())) {
      throw std::runtime_error("Shared memory queue is too large for '" + shmname + "'");
    }

    // a segment left under this name by an earlier process of this account
    shm_unlink(shmname.c_str());

    // create the shared memory region. A segment that is still there after
    // the unlink above belongs to somebody who could not be made to give it
    // up, and this fails rather than use it (see createSharedMem)
    int shfd = createSharedMem(shmname, access);
  
    // allocate this much data
    if (ftruncate(shfd, memLen) == -1) {
      throw std::runtime_error("Failed to truncate shared memory for '" + shmname + "': " + strerror(errno));
    }
  
    auto* mem = reinterpret_cast<uint8_t*>(mmap(nullptr, memLen, PROT_READ | PROT_WRITE, MAP_SHARED | MAP_POPULATE, shfd, 0));
    if (mem == MAP_FAILED) {
      throw std::runtime_error("Failed to map bytes out of shared memory for '" + shmname + "': " + strerror(errno));
    }
  
    // write meta data
    auto* hdr = reinterpret_cast<ShQueueHeader*>(mem);
    hdr->valsz  = qvalsz;
    hdr->count  = count;
    hdr->metasz = meta.size();
    // a queue with no metadata is legitimate, so take the buffer with data()
    // and skip the copy entirely when it is empty -- '&meta[0]' on an empty
    // vector is undefined, and aborts where libstdc++ assertions are on
    if (!meta.empty()) {
      memcpy(mem + sizeof(ShQueueHeader), meta.data(), meta.size());
    }
  
    // OK, this queue is fully initialized
    uxchg(&hdr->ready, 1);
  
    // now make this pqueue config
    auto* sqd = reinterpret_cast<ShQueueData*>(mem + metaLen);
  
    this->shmname = shmname;
    this->shmfd   = shfd;
    this->cfg.valuesz     = qvalsz;
    this->cfg.count       = count;
    this->cfg.wstate      = &sqd->wstate;
    this->cfg.readerIndex = &sqd->ri;
    this->cfg.writerIndex = &sqd->wi;
    this->cfg.data        = mem + metaLen + sizeof(ShQueueData);
  }

  ~writer() {
    shm_unlink(this->shmname.c_str());
  }

  inline const pqueue_config& config() const { return this->cfg; }

  uint8_t* next(size_t timeoutNS = 0, const std::function<void()>& timeoutF = [](){}) {
    uint32_t nwi = advance(this->wpos);

    unsigned count = PRIV_HSTORE_SPIN_MIN;

    while (PRIV_HSTORE_UNLIKELY(checkedReadIndex() == nwi)) {
      if (count < PRIV_HSTORE_SPIN_MAX) {
        // back-off the writer
        count = spin(count);
      } else {
        // the reader is behind and we've caught up with it, switch into writer-wait mode
        switch (xchg(waitState(), PRIV_HSTORE_STATE_WRITER_WAITING)) {
          case PRIV_HSTORE_STATE_UNBLOCKED:
            // we previously were unblocked
            // make sure that we still need to block the writer (in case the read index moved while we were getting here)
            // then block while we're in writer-wait state
            if (checkedReadIndex() == nwi) {
              (*waitFn)(waitState(), PRIV_HSTORE_STATE_WRITER_WAITING, timeoutNS, timeoutF);
            }
            break;
          case PRIV_HSTORE_STATE_READER_WAITING:
            // we previously were in reader-wait state (this should practically never happen)
            // since we wait to write anyway, unblock the reader and try again
            uxchg(waitState(), PRIV_HSTORE_STATE_UNBLOCKED);
            (*wakeFn)(waitState(), 1);
            break;
        }
      }
    }
    return value(this->wpos);
  }

  uint8_t* pollNext() {
    if (PRIV_HSTORE_UNLIKELY(checkedReadIndex() == advance(this->wpos))) {
      return nullptr;
    } else {
      return value(this->wpos);
    }
  }

  void push() {
    this->wpos = advance(this->wpos);
    uxchg(writeIndex(), this->wpos);

    // when the writer advances, the reader can be unblocked
    if (PRIV_HSTORE_UNLIKELY(xchg(waitState(), PRIV_HSTORE_STATE_UNBLOCKED) == PRIV_HSTORE_STATE_READER_WAITING)) {
      (*wakeFn)(waitState(), 1);
    }
  }
};

// shared memory pages can be marked as representing four possible conditions:
//   1) page is published but state is undetermined (contingent on being able to acquire another page without blocking)
//   2) page is a continuation of its transaction (intermediate in the total transaction)
//   3) page successfully terminates the transaction (commit)
//   4) page prematurely terminates the transaction (rollback)
#define PRIV_HSTORE_PAGE_STATE_TENTATIVE static_cast<uint8_t>(0)
#define PRIV_HSTORE_PAGE_STATE_CONT      static_cast<uint8_t>(1)
#define PRIV_HSTORE_PAGE_STATE_COMMIT    static_cast<uint8_t>(2)
#define PRIV_HSTORE_PAGE_STATE_ROLLBACK  static_cast<uint8_t>(3)

// writers may record data 'unreliably' (non-blocking) or 'reliably' (block iff waiting for consumer to catch up)
enum PipeQOS {
  Reliable = 0,
  Unreliable
};

// wpipe : a "write pipe" (to write an 'arbitrary-length' sequence of data) on top of writers
class wpipe {
private:
  writer*               wq;
  uint8_t*              page;
  size_t                pagesz;
  uint32_t              offset;
  PipeQOS               qos;
  size_t                timeoutNS;
  std::function<void()> timeoutF;
  size_t                unrtimeNS;

  void markPage(uint8_t c) {
    *reinterpret_cast<uint32_t*>(this->page + this->pagesz) = (static_cast<uint32_t>(c) << 24) | this->offset;
  }

  inline bool reliable() const {
    return this->qos == Reliable;
  }

  bool stepPage() {
    if (reliable()) {
      markPage(PRIV_HSTORE_PAGE_STATE_CONT);
      this->wq->push();

      this->page   = this->wq->next(this->timeoutNS, this->timeoutF);
      this->offset = 0;
      return true;
    } else {
      markPage(PRIV_HSTORE_PAGE_STATE_TENTATIVE);
      this->wq->push();
      uint8_t* npage = this->wq->pollNext();
      markPage(npage != nullptr ? PRIV_HSTORE_PAGE_STATE_CONT : PRIV_HSTORE_PAGE_STATE_ROLLBACK);

      this->page   = npage;
      this->offset = 0;
      return npage != nullptr;
    }
  }
public:
  wpipe(writer* wq, PipeQOS qos = Reliable, size_t timeoutNS = 0, const std::function<void()>& timeoutF = [](){}) : wq(wq), pagesz(wq->config().valuesz - sizeof(uint32_t)), offset(0), qos(qos), timeoutNS(timeoutNS), timeoutF(timeoutF), unrtimeNS(0) {
    if (wq->config().valuesz <= sizeof(uint32_t)) {
      throw std::runtime_error("queue page size too small for use as shared memory pipe");
    }
    this->page = wq->pollNext();
  }

  void commit() {
    if (reliable()) {
      // a reliable pipe has no page only where the queue was full (or its read
      // index, which the reader can set, said so) when the pipe was made.
      // Nothing has been written then, so there is nothing to commit
      if (PRIV_HSTORE_LIKELY(this->page != nullptr)) {
        markPage(PRIV_HSTORE_PAGE_STATE_COMMIT);
        this->wq->push();
      }
      this->page = this->wq->next(this->timeoutNS, this->timeoutF);
    } else {
      if (PRIV_HSTORE_LIKELY(this->page != nullptr)) {
        markPage(PRIV_HSTORE_PAGE_STATE_COMMIT);
        this->wq->push();
      }
      this->page = this->wq->pollNext();

      // allow unreliable producers to process timeout events
      if (PRIV_HSTORE_UNLIKELY(this->page == nullptr)) {
        if (this->unrtimeNS == 0) {
          this->unrtimeNS = internal::spin::poll_tickNS();
        } else if (internal::spin::poll_tickNS() - this->unrtimeNS >= this->timeoutNS) {
          this->timeoutF();
          this->unrtimeNS = 0;
        }
      }
    }
    this->offset = 0;
  }

  void rollback() {
    if (PRIV_HSTORE_LIKELY(this->page != nullptr)) {
      markPage(PRIV_HSTORE_PAGE_STATE_ROLLBACK);
      this->wq->push();
    }
    this->page   = reliable() ? this->wq->next(this->timeoutNS, this->timeoutF) : this->wq->pollNext();
    this->offset = 0;
  }

  bool hasSpaceFor(size_t sz) const {
    return (this->page != nullptr) && sz < (this->pagesz - this->offset);
  }

  // write a block of bytes within a frame
  bool write(const uint8_t* src, size_t sz) {
    // we might enter here without a page: an unreliable pipe drops the data,
    // and a reliable one (see 'commit') waits for a page to put it in
    //
    // (the constructor can't wait for that page: a storage group makes its
    //  pipe with a lock held that the timeout function takes)
    if (PRIV_HSTORE_UNLIKELY(!this->page)) {
      if (!reliable()) {
        return false;
      }
      this->page = this->wq->next(this->timeoutNS, this->timeoutF);
    }

    size_t remsz = this->pagesz - this->offset;

    // most of the time we'll be writing small chunks of data
    if (PRIV_HSTORE_LIKELY(sz < remsz)) {
      memcpy(this->page + this->offset, src, sz);
      this->offset += sz;
      return true;
    }

    // now we might cross any number of pages
    // write the src prefix to the remaining page space
    // write all intermediate complete pages
    // write the src suffix to the last page
    memcpy(this->page + this->offset, src, remsz);
    this->offset += remsz;

    size_t so = remsz;
    while (stepPage() && sz - so >= this->pagesz) {
      memcpy(this->page, src + so, this->pagesz);
      this->offset = this->pagesz;
      so += this->pagesz;
    }
    if (this->page == nullptr) {
      return false;
    } else {
      if (so < sz) {
        this->offset = sz - so;
        memcpy(this->page, src + so, this->offset);
      }
      return true;
    }
  }
};

struct QueueConnection {
  int         shfd;
  uint8_t*    data;
  size_t      datasz;
  size_t      pagesz;
  std::string shmname;
};

inline QueueConnection consumeQueue(const std::string& shmname, std::optional<uid_t> peerUid = std::nullopt,
                                    SharedMemAccess access = SharedMemAccess::Owner) {
  // sections of shared memory are aligned to page boundaries
  long pagesz = sysconf(_SC_PAGESIZE);
  if (pagesz == -1) {
    throw std::runtime_error("Failed to query system page size for '" + shmname + "': " + strerror(errno));
  }

  // see if we can open this shared memory region
  // (this never creates the segment, so it has no mode to give)
  //
  // On Linux the segment is a file that its producer owns, and the owner of a
  // file may take a lease on it. An open of a leased file waits for the lease
  // to be given up, or for the kernel to take it away (lease-break-time, 45
  // seconds by default). hog opens segments on the thread that serves every
  // group, so the open must fail instead of waiting, which is what O_NONBLOCK
  // asks for. The flag means nothing else for a shared memory segment. It is
  // not passed elsewhere, where there are no leases and where shm_open need
  // not accept it.
#if defined(__linux__)
  int shfd = shm_open(shmname.c_str(), O_RDWR | O_NONBLOCK, 0);
#else
  int shfd = shm_open(shmname.c_str(), O_RDWR, 0);
#endif
  if (shfd == -1) {
    throw std::runtime_error("Failed to open shared memory for '" + shmname + "': " + strerror(errno));
  }

  // make sure that the region has been sized
  struct stat msb;
  if (fstat(shfd, &msb) < 0) {
    close(shfd);
    throw std::runtime_error("Failed to stat shared memory for '" + shmname + "': " + strerror(errno));
  }
  if (peerUid && (msb.st_uid != *peerUid ||
                  (msb.st_mode & 07777) != sharedMemMode(access))) {
    close(shfd);
    throw std::runtime_error("Shared memory for '" + shmname + "' must belong to the registering peer and match its access mode");
  }
  if (msb.st_size < static_cast<off_t>(sizeof(ShQueueHeader))) {
    close(shfd);
    throw std::runtime_error("Shared memory for '" + shmname + "' is not ready");
  }

  // map memory for this data, ensure it is in a good state
  //
  // (without MAP_POPULATE: the size is whatever the producer made its file,
  // and nothing in the file has been checked yet. Populating a shared mapping
  // allocates every page that the file does not have, and a file can be
  // extended to any size for nothing, so a segment with one page written had
  // this process allocate as much shared memory as there was, on the thread
  // that called. A writer populates its own queue when it makes it, so for
  // its segment this costs the reader a minor fault on its first use of each
  // page and no more.)
  auto* mem = reinterpret_cast<uint8_t*>(mmap(nullptr, msb.st_size, PROT_READ | PROT_WRITE, MAP_SHARED, shfd, 0));
  if (mem == MAP_FAILED) {
    close(shfd);
    throw std::runtime_error("Failed to map bytes out of shared memory for '" + shmname + "': " + strerror(errno));
  }

  if (reinterpret_cast<ShQueueHeader*>(mem)->ready == 0u) {
    munmap(mem, msb.st_size);
    close(shfd);
    throw std::runtime_error("Not ready to consume shared memory for '" + shmname + "'");
  }

  QueueConnection c;
  c.shfd    = shfd;
  c.data    = mem;
  c.datasz  = msb.st_size;
  c.pagesz  = pagesz;
  c.shmname = shmname;
  return c;
}

inline QueueConnection consumeGroup(const std::string& gname, const ProcThread& pt) {
  return consumeQueue(sharedMemName(gname, pt));
}

// a queue segment's header says where everything else in it is, and the
// writer that filled it in shares the segment with this reader: hog's group
// socket lets any process that can reach it hand over a segment, and one
// producer must not be able to take down a collector serving every other
// group. Hold the header to the segment it describes before any of it is
// used as a position -- metasz placed the control block and the data outside
// the mapping (a fault on the first poll), and a count of zero made
// nextIndex divide by zero.
[[noreturn]] inline void badQueueHeader(const QueueConnection& qc, const std::string& why) {
  throw std::runtime_error("Invalid queue header in '" + qc.shmname + "': " + why);
}

// checks a header the caller owns. Given a pointer into the segment this
// proves nothing about what a later load from the segment sees (the writer
// can store to it in between): use readQueueHeader for that
inline void checkQueueHeader(const QueueConnection& qc, const ShQueueHeader* hdr) {
  if (qc.datasz < sizeof(ShQueueHeader)) {
    badQueueHeader(qc, "segment is too small to hold a queue header");
  }
  if (hdr->metasz > qc.datasz - sizeof(ShQueueHeader)) {
    badQueueHeader(qc, "meta-data section runs past the end of the segment");
  }

  size_t metaLen = align<size_t>(sizeof(ShQueueHeader) + hdr->metasz, qc.pagesz);
  if (metaLen > qc.datasz || qc.datasz - metaLen < sizeof(ShQueueData)) {
    badQueueHeader(qc, "queue control block runs past the end of the segment");
  }

  size_t avail = qc.datasz - metaLen - sizeof(ShQueueData);
  if (hdr->count == 0) {
    badQueueHeader(qc, "queue holds no values");
  }
  if (hdr->valsz == 0 || hdr->valsz > avail / hdr->count) {
    badQueueHeader(qc, "queue values run past the end of the segment");
  }
}

// the writer can still store to the header after it has been checked, so a
// field loaded from the segment for the check and loaded again to be used is
// two values, and only the first was held to anything: a metasz switched
// between the two loads placed the control block outside the mapping after
// all, where the reader then stored its wait state and read index. Each field
// is loaded from the segment exactly once (through a volatile lvalue, so that
// a load is not repeated on our behalf), the copy is what gets checked, and
// the copy is all the caller gets.
inline ShQueueHeader readQueueHeader(const QueueConnection& qc) {
  if (qc.datasz < sizeof(ShQueueHeader)) {
    badQueueHeader(qc, "segment is too small to hold a queue header");
  }

  const auto* shhdr = reinterpret_cast<const volatile ShQueueHeader*>(qc.data);
  ShQueueHeader hdr;
  hdr.ready  = shhdr->ready;
  hdr.valsz  = shhdr->valsz;
  hdr.count  = shhdr->count;
  hdr.metasz = shhdr->metasz;

  checkQueueHeader(qc, &hdr);
  return hdr;
}

// read data out of shared memory
class reader {
private:
  int            shfd;
  const uint8_t* metad;
  size_t         metasz;
  pqueue_config  cfg;
  WaitFn         waitFn;
  WakeFn         wakeFn;

  inline volatile uint32_t* waitState()                     const { return this->cfg.wstate; }
  inline volatile uint32_t* readIndex()                     const { return this->cfg.readerIndex; }
  inline volatile uint32_t* writeIndex()                    const { return this->cfg.writerIndex; }
  // the read and write indexes live in the segment, where the writer can put
  // anything in them, and they are otherwise only compared with each other --
  // an index past the end of the queue addressed memory outside the mapping.
  // One predictable comparison here is nothing beside the shared-memory
  // traffic this sits on.
  inline uint8_t*           value(size_t i)                 const {
    if (PRIV_HSTORE_UNLIKELY(i >= this->cfg.count)) {
      throw std::runtime_error("queue index " + std::to_string(i) + " out of range for a queue of " + std::to_string(this->cfg.count) + " values");
    }
    return this->cfg.data + (i*this->cfg.valuesz);
  }
  inline uint32_t           nextIndex(volatile uint32_t* i) const { return (*i + 1) % this->cfg.count; }

  // The write index is only compared with the read index, to tell whether the
  // queue is empty, and pop() keeps the read index inside the queue. A write
  // index at or past the end of the queue never equalled it: the queue was
  // never empty, and its reader went around the same pages for good with
  // nothing more from the writer. So it is held to the queue where it is
  // loaded, as value() holds the read index. A writer only ever publishes a
  // position inside the queue (writer::push).
  inline uint32_t           writePosition()                 const {
    const uint32_t wi = *writeIndex();
    if (PRIV_HSTORE_UNLIKELY(wi >= this->cfg.count)) {
      throw std::runtime_error("queue write index " + std::to_string(wi) + " out of range for a queue of " + std::to_string(this->cfg.count) + " values");
    }
    return wi;
  }

  // is a read waiting for the writer to say how a page that it has published ends?
  bool undecided = false;

  // A reader can stop part way through a transaction that takes several pages
  // (on an error, or when its producer disconnects). The pages it has read are
  // gone from the queue, and to the next reader of that queue the rest of them
  // would look like the start of a transaction. So where the reader is, with
  // respect to transactions, is kept in the queue with its read index. It is
  // loaded once: after that this reader is the only one to change it, and
  // only stores to it when it does.
  volatile uint32_t* midtxnp;
  bool               midtxn;

  inline void setMidTransaction(bool b) {
    if (PRIV_HSTORE_UNLIKELY(this->midtxn != b)) {
      this->midtxn   = b;
      *this->midtxnp = b ? 1 : 0;
    }
  }
public:
  reader(const QueueConnection& qc, const WaitPolicy wp) : shfd(qc.shfd), waitFn(hobbes::storage::waitFn(wp)), wakeFn(hobbes::storage::wakeFn(wp)) {
    // prepare to read the queue description
    const ShQueueHeader hdr = readQueueHeader(qc);
    auto         metaLen = align<size_t>(sizeof(ShQueueHeader) + hdr.metasz, qc.pagesz);
    auto*   sqd     = reinterpret_cast<ShQueueData*>(qc.data + metaLen);

    // now we should have enough to read out of this queue
    this->metad           = qc.data + sizeof(ShQueueHeader);
    this->metasz          = hdr.metasz;
    this->cfg.valuesz     = hdr.valsz;
    this->cfg.count       = hdr.count;
    this->cfg.wstate      = &sqd->wstate;
    this->cfg.readerIndex = &sqd->ri;
    this->cfg.writerIndex = &sqd->wi;
    this->cfg.data        = qc.data + metaLen + sizeof(ShQueueData);
    this->midtxnp         = &sqd->midtxn;
    this->midtxn          = *this->midtxnp != 0;
  }

  ~reader() {
    close(this->shfd);
  }

  inline const pqueue_config& config() const { return this->cfg; }

  // access queue init data; (null,0) if no data was specified
  using MetaData = std::pair<const uint8_t *, size_t>;
  MetaData meta() const {
    return MetaData(this->metad, this->metasz);
  }

  // get the next value in the queue, blocking if necessary
  uint8_t* next(size_t timeoutNS, const std::function<void()>& timeoutF) {
    uint32_t ri = *readIndex();

    unsigned count = PRIV_HSTORE_SPIN_MIN;
  
    while (PRIV_HSTORE_UNLIKELY(writePosition() == ri)) {
      if (count < PRIV_HSTORE_SPIN_MAX) {
        // try back-off the reader
        count = spin(count);
      } else {
        // there's nothing to read, switch into reader-wait mode
        switch (xchg(waitState(), PRIV_HSTORE_STATE_READER_WAITING)) {
          case PRIV_HSTORE_STATE_READER_WAITING:
          // for some reason (e.g. resuming on a shm block which was being operated
          // upon by an writer/reader instance that unnaturally terminated)
          // this reader is in this state but not waiting as in the UNBLOCKED
          // case. Just do UNBLOCKED case to resolve the potential infinite loop.
          case PRIV_HSTORE_STATE_UNBLOCKED:
            // we previously were unblocked
            // make sure that we still need to block the reader (in case the write index moved while we were getting here)
            // then block while we're in reader-wait state
            if (writePosition() == ri) {
              (*waitFn)(waitState(), PRIV_HSTORE_STATE_READER_WAITING, timeoutNS, timeoutF);
            }
            break;
          case PRIV_HSTORE_STATE_WRITER_WAITING:
            // we previously were in writer-wait state (this should practically never happen)
            // since we wait to read anyway, unblock the writer and try again
            uxchg(waitState(), PRIV_HSTORE_STATE_UNBLOCKED);
            (*wakeFn)(waitState(), 1);
            break;
        }
      }
    }
    return value(*readIndex());
  }

  // get the next value in the queue if one is present, else null
  uint8_t* pollNext() {
    if (PRIV_HSTORE_UNLIKELY(writePosition() == *readIndex())) {
      return nullptr;
    } else {
      return value(*readIndex());
    }
  }

  // remove the next value from the queue (increment the read index)
  void pop() {
    uxchg(readIndex(), nextIndex(readIndex()));
  
    // when the reader advances, the writer can be unblocked
    if (PRIV_HSTORE_UNLIKELY(xchg(waitState(), PRIV_HSTORE_STATE_UNBLOCKED) == PRIV_HSTORE_STATE_WRITER_WAITING)) {
      (*wakeFn)(waitState(), 1);
    }
  }

  // will the next page in the queue continue a transaction that has already been read in part?
  bool midTransaction() const { return this->midtxn; }

  // remove the next value from the queue, as 'pop', where it is a page in the given (final) state
  //
  // (the note that a transaction continues is made before the page that says
  //  so is removed, and withdrawn after the page that ends it is, so that a
  //  reader that is killed in between leaves the next one to skip too much
  //  rather than to read payload as the start of a transaction)
  void popPage(uint8_t state) {
    const bool continues = state == PRIV_HSTORE_PAGE_STATE_CONT;
    if (continues) {
      setMidTransaction(true);
    }
    pop();
    if (!continues) {
      setMidTransaction(false);
    }
  }

  // Wait for the writer to say how a page ends, given the page's end word,
  // and return that word.
  //
  // An unreliable producer publishes a page as tentative and decides what
  // state it is in a few instructions later (wpipe::stepPage), so this is
  // normally over at the first look. But the state is the producer's to set,
  // and one that never sets it (it was killed in between, or it is not a
  // wpipe at all) would hold its reader here for good. So the timeout
  // function is called from this wait as it is from the wait on an empty
  // queue, and pageUndecided() tells it which of the two it was called from.
  // (With no timeout there is nothing to call, and the wait has no end.)
  //
  // The time is counted here, across every change to the word: the rest of
  // the word is the producer's as well, and a wait that started again when
  // any of it changed could be kept from ever reaching its timeout.
  uint32_t waitForPageState(const volatile uint32_t* pend, size_t timeoutNS, const std::function<void()>& timeoutF) {
    uint32_t end = *pend;
    if (PRIV_HSTORE_UNLIKELY((end >> 24) == PRIV_HSTORE_PAGE_STATE_TENTATIVE)) {
      struct Waiting {
        bool* undecided;
        explicit Waiting(bool* u) : undecided(u) { *undecided = true; }
        ~Waiting() { *undecided = false; }
      } waiting(&this->undecided);

      long t0 = (timeoutNS != 0) ? internal::spin::poll_tickNS() : 0;
      while (true) {
        for (size_t c = 0; c < 4096; ++c) {
          end = *pend;
          if ((end >> 24) != PRIV_HSTORE_PAGE_STATE_TENTATIVE) {
            return end;
          }
        }
        if (timeoutNS != 0) {
          const long t1 = internal::spin::poll_tickNS();
          if (static_cast<size_t>(t1 - t0) >= timeoutNS) {
            timeoutF();
            t0 = t1;
          }
        }
      }
    }
    return end;
  }

  // is a read held up on a page whose writer has not said how it ends? A
  // timeout function can't tell from the wait state, which is only set to
  // "reader waiting" for an empty queue.
  bool pageUndecided() const { return this->undecided; }

  // wait for the next page in the queue and remove it without reading it
  void discardPage(size_t timeoutNS, const std::function<void()>& timeoutF) {
    if (this->cfg.valuesz <= sizeof(uint32_t)) {
      throw std::runtime_error("queue page size too small for use as shared memory pipe");
    }
    uint8_t* page = next(timeoutNS, timeoutF);

    // (an unreliable producer publishes a page before it has decided what state the page is in)
    const volatile uint32_t* pend = reinterpret_cast<const uint32_t*>(page + this->cfg.valuesz - sizeof(uint32_t));
    popPage(static_cast<uint8_t>(waitForPageState(pend, timeoutNS, timeoutF) >> 24));
  }
};

// rpipe : a "read pipe" on top of readers
class rpipe {
private:
  reader* rq;
  const uint8_t* page;
  size_t         pagesz;
  uint32_t       offset;
  bool           skip; // is there the rest of a transaction to skip, before the first one that can be read?
public:
  rpipe(reader* rq) : rq(rq), page(nullptr), pagesz(rq->config().valuesz - sizeof(uint32_t)), offset(0), skip(rq->midTransaction()) {
    if (rq->config().valuesz <= sizeof(uint32_t)) {
      throw std::runtime_error("queue page size too small for use as shared memory pipe");
    }
  }

  // read a range of bytes out of the 'pipe' into a user-supplied buffer
  size_t read(uint8_t* dst, size_t sz, uint8_t* state, size_t timeoutNS, const std::function<void()>& timeoutF) {
    if (this->page == nullptr) {
      if (PRIV_HSTORE_UNLIKELY(this->skip)) {
        // an earlier reader of this queue stopped in the middle of a transaction, whose start is lost
        while (this->rq->midTransaction()) {
          this->rq->discardPage(timeoutNS, timeoutF);
        }
        this->skip = false;
      }
      this->page = this->rq->next(timeoutNS, timeoutF);
    }
  
    size_t doff = 0;
  
    while (sz != 0 && (this->page != nullptr)) {
      // how much can we copy out of the current page into the dest buffer?
      const volatile uint32_t* pend      = reinterpret_cast<const uint32_t*>(this->page + this->pagesz);
      size_t                   rpagesz   = *pend & ~(0xFF << 24);

      // the low 24 bits of a page's end word say how much of the page the
      // writer filled, and they came from the writer: a page of 64 bytes
      // claiming 0xFFFFFF of them copied ~16MB out of the mapping, and a
      // count behind the read offset wrapped 'rpagesz - offset' into a copy
      // of nearly the whole address space
      if (PRIV_HSTORE_UNLIKELY(rpagesz > this->pagesz || rpagesz < this->offset)) {
        throw std::runtime_error("queue page claims " + std::to_string(rpagesz) + " bytes of a " + std::to_string(this->pagesz) + " byte page (read offset " + std::to_string(this->offset) + ")");
      }

      size_t                   availPage = rpagesz - this->offset;
      size_t                   csz       = (sz < availPage) ? sz : availPage;
  
      // copy as much as we can
      memcpy(dst + doff, this->page + this->offset, csz);
  
      // step through this segment we've copied
      this->offset += csz;
      doff         += csz;
      sz           -= csz;
  
      // if we've hit the end of the page, mark it done and then try for the next one
      if (this->offset == rpagesz) {
        // wait for the producer to decide what state the page is in
        uint8_t ps = static_cast<uint8_t>(this->rq->waitForPageState(pend, timeoutNS, timeoutF) >> 24);
        if (state != nullptr) *state = ps;

        // if this page is just a continuation, continue reading
        // else we've terminated a transaction
        this->rq->popPage(ps);
        this->page   = (ps == PRIV_HSTORE_PAGE_STATE_CONT) ? this->rq->pollNext() : nullptr;
        this->offset = 0;
      }
    }
  
    return doff;
  }
};

/*****************************
 *
 * store<T> : the main interface for type-directed storage into shared memory pipes
 *
 *****************************/
template <typename T, typename P = void>
  struct store {
  };

template <typename T> struct store<const T*> : store<T*> {};

#define PRIV_HSTORE_DEFINE_PRIMTYS(T, n) \
  template <> \
    struct store<T> { \
      static const bool can_memcpy = true; \
      static ty::desc    type()                      { return ty::prim(n); } \
      static size_t      size(const T&)              { return sizeof(T); } \
      static bool        write(wpipe& p, const T& x) { return p.write(reinterpret_cast<const uint8_t*>(&x), sizeof(x)); } \
    }

PRIV_HSTORE_DEFINE_PRIMTYS(bool,     "bool");
PRIV_HSTORE_DEFINE_PRIMTYS(uint8_t,  "byte");
PRIV_HSTORE_DEFINE_PRIMTYS(char,     "char");
PRIV_HSTORE_DEFINE_PRIMTYS(int16_t,  "short");
PRIV_HSTORE_DEFINE_PRIMTYS(uint16_t, "short");
PRIV_HSTORE_DEFINE_PRIMTYS(int32_t,  "int");
PRIV_HSTORE_DEFINE_PRIMTYS(uint32_t, "int");
PRIV_HSTORE_DEFINE_PRIMTYS(int64_t,  "long");
PRIV_HSTORE_DEFINE_PRIMTYS(uint64_t, "long");
#if defined(__APPLE__) && defined(__MACH__)
PRIV_HSTORE_DEFINE_PRIMTYS(size_t, "long");
#endif
PRIV_HSTORE_DEFINE_PRIMTYS(__int128, "int128");
PRIV_HSTORE_DEFINE_PRIMTYS(float,    "float");
PRIV_HSTORE_DEFINE_PRIMTYS(double,   "double");

// store unit
template <>
  struct store<unit> {
    static const bool can_memcpy = false;
    static ty::desc type()                     { return ty::prim("unit"); }
    static size_t   size()                     { return 0; }
    static bool     write(wpipe&, const unit&) { return true; }
  };

// store fixed-length arrays
template <typename T, size_t N>
  struct fixedArrTyDesc { static ty::desc type() { return ty::array(store<T>::type(), ty::nat(N)); } };

template <typename T, size_t N>
  struct store<T[N], typename tbool<store<T>::can_memcpy>::type> : public fixedArrTyDesc<T,N> {
    static const bool can_memcpy = true;
    static size_t size (const T (&)[N])           { return sizeof(T)*N; }
    static bool   write(wpipe& p, const T (&v)[N]) { return p.write(reinterpret_cast<const uint8_t*>(v), sizeof(T)*N); }
  };
template <typename T, size_t N>
  struct store<std::array<T, N>, typename tbool<store<T>::can_memcpy>::type> : public fixedArrTyDesc<T, N> {
    static const bool can_memcpy = true;
    static size_t size (const std::array<T, N>&)             { return sizeof(T)*N; }
    static bool   write(wpipe& p, const std::array<T, N>& x) { return p.write(reinterpret_cast<const uint8_t*>(&x), size(x)); }
  };
template <typename T, size_t N>
  struct store<T[N], typename tbool<!store<T>::can_memcpy>::type> : public fixedArrTyDesc<T,N> {
    static const bool can_memcpy = false;
    static size_t size(const T (&v)[N])            { size_t s = 0; for (size_t i = 0; i < N; ++i) { s += store<T>::size(v[i]); } return s; }
    static bool   write(wpipe& p, const T (&v)[N]) { for (size_t i = 0; i < N; ++i) { if (!store<T>::write(p, v[i])) { return false; } } return true; }
  };
template <typename T, size_t N>
  struct store<std::array<T, N>, typename tbool<!store<T>::can_memcpy>::type> : public fixedArrTyDesc<T, N> {
    static const bool can_memcpy = false;
    static size_t size (const std::array<T, N>& x)           { size_t n = 0; for (size_t i = 0; i < N; ++i) { n += store<T>::size(x[i]); } return n; }
    static bool   write(wpipe& p, const std::array<T, N>& x) { for (size_t i = 0; i < N; ++i) { if (!store<T>::write(p, x[i])) return false; } return true; }
  };

// store strings
template <>
  struct store<const char*> {
    static const bool can_memcpy = false;
    static ty::desc type ()                        { return ty::array(ty::prim("char")); }
    static size_t   size (const char* s)           { return sizeof(size_t) + strlen(s); }
    static bool     write(wpipe& p, const char* s) { size_t n = strlen(s); return store<size_t>::write(p, n) && p.write(reinterpret_cast<const uint8_t*>(s), n); }
  };
template <>
  struct store<char*> {
    static const bool can_memcpy = false;
    static ty::desc type ()                  { return ty::array(ty::prim("char")); }
    static size_t   size (char* s)           { return sizeof(size_t) + strlen(s); }
    static bool     write(wpipe& p, char* s) { size_t n = strlen(s); return store<size_t>::write(p, n) && p.write(reinterpret_cast<const uint8_t*>(s), n); }
  };
template <>
  struct store<std::string> {
    static const bool can_memcpy = false;
    static ty::desc type ()                               { return ty::array(ty::prim("char")); }
    static size_t   size (const std::string& s)           { return sizeof(size_t) + s.size(); }
    static bool     write(wpipe& p, const std::string& s) { size_t n = s.size(); return store<size_t>::write(p, n) && p.write(reinterpret_cast<const uint8_t*>(s.data()), n); }
  };

// support storage of vectors
template <typename T>
  struct store<std::vector<T>, typename tbool<store<T>::can_memcpy>::type> {
    static const bool can_memcpy = false;
    static ty::desc type ()                                   { return ty::array(store<T>::type()); }
    static size_t   size (const std::vector<T>& xs)           { return sizeof(size_t) + (xs.size() * sizeof(T)); }
    static bool     write(wpipe& p, const std::vector<T>& xs) { size_t n = xs.size(); return store<size_t>::write(p, n) && p.write(reinterpret_cast<const uint8_t*>(&xs[0]), n * sizeof(T)); }
  };

template <typename T>
  struct store<std::vector<T>, typename tbool<!store<T>::can_memcpy>::type> {
    static const bool can_memcpy = false;
    static ty::desc type() { return ty::array(store<T>::type()); }
    static size_t size(const std::vector<T>& xs) {
      size_t t = sizeof(size_t);
      for (const auto& x : xs) {
        t += store<T>::size(x);
      }
      return t;
    }
    static bool write(wpipe& p, const std::vector<T>& xs) {
      size_t n = xs.size();
      if (!store<size_t>::write(p, n)) {
        return false;
      }
      for (const auto& x : xs) {
        if (!store<T>::write(p, x)) {
          return false;
        }
      }
      return true;
    }
  };

template <>
  struct store<std::vector<bool>> {
    static const bool can_memcpy = false;
    static ty::desc type() { return ty::array(store<bool>::type()); }
    static size_t size(const std::vector<bool>& xs) { return sizeof(size_t) + (xs.size() * sizeof(bool)); }
    static bool write(wpipe& p, const std::vector<bool>& xs) {
      size_t n = xs.size();
      if (!store<size_t>::write(p, n)) { return false; }
      for (const auto& x : xs) {
        if (!store<bool>::write(p, x)) {
          return false;
        }
      }
      return true;
    }
  };

template <typename T>
  struct store<array<T>*, typename tbool<store<T>::can_memcpy>::type> {
    static const bool can_memcpy = false;
    static ty::desc type() { return ty::array(store<T>::type()); }
    static size_t size(const array<T>* xs) { return sizeof(size_t) + xs->size * sizeof(T); }
    static bool write(wpipe& p, const array<T>* xs) { return p.write(reinterpret_cast<const uint8_t*>(xs), size(xs)); }
  };

template <typename T>
  struct store<array<T>*, typename tbool<!store<T>::can_memcpy>::type> {
    static const bool can_memcpy = false;
    static ty::desc type() { return ty::array(store<T>::type()); }
    static size_t size(const array<T>* xs) {
      size_t size = sizeof(size_t);
      for (const auto & x : xs) {
        size += store<T>::size(x);
      }
      return size;
    }
    static bool write(wpipe& p, const array<T>* xs) {
      if (!store<size_t>::write(p, xs->size)) {
        return false;
      }
      for (const auto & x : xs) {
        if (!store<T>::write(p, x)) {
          return false;
        }
      }
      return true;
    }
  };

/*
 * store tuples (this gets a little complicated)
 */

// a generic method to write tuples as a last resort
template <size_t i, size_t n, typename ... Ts>
  struct storeTupleDef {
    using H = typename nth<i, Ts...>::type;
    using offs = typename tuple<Ts...>::offs;
    using Recurse = storeTupleDef<i + 1, n, Ts...>;

    static void fieldDefs(ty::Struct::Fields* fs) {
      fs->push_back(ty::Struct::Field(".f" + hobbes::string::from(i), static_cast<int>(offsetAt<i, offs>::value), store<H>::type()));
      Recurse::fieldDefs(fs);
    }
    static ty::desc type() { ty::Struct::Fields fs; fieldDefs(&fs); return ty::record(fs); }

    static size_t size(const tuple<Ts...>& x) {
      return store<H>::size(x.template at<i>()) + Recurse::size(x);
    }

    static bool incrWrite(wpipe& p, const tuple<Ts...>& x) {
      return store<H>::write(p, x.template at<i>()) &&
             Recurse::incrWrite(p, x);
    }
  };
template <size_t n, typename ... Ts>
  struct storeTupleDef<n, n, Ts...> {
    static void fieldDefs(ty::Struct::Fields*)         { }
    static ty::desc type()                             { return ty::prim("unit"); }
    static size_t size(const tuple<Ts...>&)            { return  0; }
    static bool incrWrite(wpipe&, const tuple<Ts...>&) { return true; }
  };

// when we store standard-layout tuples, we can only bulk memcpy them if:
//   * all fields up to the last one are packed (no internal padding, but trailing padding is ok since we can truncate it with memcpy)
//   * all field types can be memcopied
template <typename T, typename P = void>
  struct storeStdLayoutTuple { };

template <typename ... Ts>
  struct all_memcpyableFs { static const bool value = true; };
template <typename T, typename ... Ts>
  struct all_memcpyableFs<T, Ts...> { static const bool value = store<T>::can_memcpy && all_memcpyableFs<Ts...>::value; };

// the whole tuple can be memcopied
//   e.g.: int*int
template <typename ... Ts>
  struct storeStdLayoutTuple<tuple<Ts...>, typename tbool<tuple<Ts...>::packed && all_memcpyableFs<Ts...>::value>::type> {
    static const bool can_memcpy = true;
    static ty::desc type()                                 { return storeTupleDef<0, sizeof...(Ts), Ts...>::type(); }
    static size_t   size(const tuple<Ts...>&)              { return sizeof(tuple<Ts...>); }
    static bool     write(wpipe& p, const tuple<Ts...>& t) { return p.write(reinterpret_cast<const uint8_t*>(&t), sizeof(t)); }
  };

// the tuple prefix can be memcopied but the whole thing can't because it has trailing padding
//   e.g.: double*int
template <typename ... Ts>
  struct storeStdLayoutTuple<tuple<Ts...>, typename tbool<!tuple<Ts...>::packed && tuple<Ts...>::offs::packed && all_memcpyableFs<Ts...>::value>::type> {
    static const bool can_memcpy = false;
    static ty::desc type()                                 { return storeTupleDef<0, sizeof...(Ts), Ts...>::type(); }
    static size_t   size(const tuple<Ts...>&)              { return tuple<Ts...>::offs::size; }
    static bool     write(wpipe& p, const tuple<Ts...>& t) { return p.write(reinterpret_cast<const uint8_t*>(&t), tuple<Ts...>::offs::size); }
  };

// the tuple can't be memcopied
template <typename ... Ts>
  struct storeStdLayoutTuple<tuple<Ts...>, typename tbool<(!tuple<Ts...>::packed && !tuple<Ts...>::offs::packed) || !all_memcpyableFs<Ts...>::value>::type> {
    static const bool can_memcpy = false;
    using Reflect = storeTupleDef<0, sizeof...(Ts), Ts...>;
    static ty::desc type()                                 { return Reflect::type(); }
    static size_t   size(const tuple<Ts...>& t)            { return Reflect::size(t); }
    static bool     write(wpipe& p, const tuple<Ts...>& t) { return Reflect::incrWrite(p, t); }
  };

// many types can be stored "as if" some standard layout tuple
// those types can describe themselves however they would like, then defer to this implementation to actually write and compute size
template <typename R, typename T>
  struct storeAsIfTuple {
    static const bool can_memcpy = storeStdLayoutTuple<T>::can_memcpy;

    static size_t size (const R& r)           { return storeStdLayoutTuple<T>::size(*reinterpret_cast<const T*>(&r)); }
    static bool   write(wpipe& p, const R& r) { return storeStdLayoutTuple<T>::write(p, *reinterpret_cast<const T*>(&r)); }
  };

// store pairs
template <typename U, typename V>
  struct store<std::pair<U,V>> : public storeAsIfTuple<std::pair<U,V>, tuple<U,V>> {
    static ty::desc type() { return storeStdLayoutTuple<tuple<U,V>>::type(); }
  };

// store reflective structs
#define DEFINE_HSTORE_STRUCT(T, FIELDS...) DEFINE_STRUCT(T, FIELDS)

struct defStructF {
  ty::Struct::Fields* fs;
  defStructF(ty::Struct::Fields* fs) : fs(fs) { }
  template <typename T>
    void visit(const char* fname) {
      this->fs->push_back(ty::Struct::Field(fname, -1, store<T>::type()));
    }
};
template <typename T>
  struct store<T, typename tbool<T::is_hmeta_struct>::type> : public storeAsIfTuple<T, typename T::as_tuple_type> {
    static std::string storageName() { return T::_hmeta_struct_type_name(); }

    static ty::desc type() {
      ty::Struct::Fields fs;
      defStructF df(&fs);
      T::meta(df);
      return ty::record(fs);
    }
  };

// this macro is deprecated, but has been used to define a struct to record s.t. it stores via memcpy
// for backward compatibility, assert that a packed struct is packed
// this breaks if users don't declare structs in a way that would be packed without the packed annotation
// but allows all structs that happen to be packed to share the same memcpy logic
#define DEFINE_PACKED_HSTORE_STRUCT(T, FIELDS...) \
  DEFINE_STRUCT(T, FIELDS); \
  static_assert(::hobbes::storage::storeStdLayoutTuple<T::as_tuple_type>::can_memcpy, "declaration of packed struct found inconsistent with internal padding (add explicit fields or re-order fields to eliminate padding)")

// support storing "struct views" (select fields / const accessor functions) out of a type
template <typename T, typename F>
  static F T::* resolve(F T::*);
template <typename T, typename R>
  static auto resolve(R (T::*K)() const) -> decltype(K);

template <typename T> struct member;

template <typename T, typename F>
  struct member<F T::*> {
    using type = F;
    using Acc = F T::*;
    static const F& read(const T& x, Acc a) { return x.*a; }
  };
template <typename T, typename F>
  struct member<F (T::*)() const> {
    using type = F;
    using Acc = F (T::*)() const;
    static F read(const T& x, Acc a) { return (x.*a)(); }
  };

#define PRIV_HSTORE_DSV_T(f)         member<decltype(resolve(&SelfT::f))>::type
#define PRIV_HSTORE_DSV_READ(f)      member<decltype(resolve(&SelfT::f))>::read(x, std::integral_constant<member<decltype(resolve(&SelfT::f))>::Acc, &SelfT::f>::value)
#define PRIV_HSTORE_DSV_DEF_FIELD(f) fs.push_back(ty::Struct::Field(#f, -1, store<PRIV_HSTORE_DSV_T(f)>::type()));
#define PRIV_HSTORE_DSV_SIZE(f)      + store< PRIV_HSTORE_DSV_T(f) >::size(PRIV_HSTORE_DSV_READ(f))
#define PRIV_HSTORE_DSV_WRITE(f)     && store< PRIV_HSTORE_DSV_T(f) >::write(p, PRIV_HSTORE_DSV_READ(f))

#define DEFINE_HSTORE_STRUCT_VIEW(T, FIELDS...) \
  namespace hobbes { namespace storage { \
    template <> \
      struct store<T> { \
        typedef T SelfT; \
        static std::string storageName() { return #T; } \
        static ty::desc type() { ty::Struct::Fields fs; PRIV_HPPF_MAPL(PRIV_HSTORE_DSV_DEF_FIELD, FIELDS); return ty::record(fs); } \
        static size_t size(const T& x) { return 0 PRIV_HPPF_MAPL(PRIV_HSTORE_DSV_SIZE, FIELDS); } \
        static bool write(wpipe& p, const T& x) { return true PRIV_HPPF_MAPL(PRIV_HSTORE_DSV_WRITE, FIELDS); } \
      }; \
    template <> \
      struct store<T*> { \
        typedef T SelfT; \
        static std::string storageName() { return #T; } \
        static ty::desc type() { ty::Struct::Fields fs; PRIV_HPPF_MAPL(PRIV_HSTORE_DSV_DEF_FIELD, FIELDS); return ty::record(fs); } \
        static size_t size(const T* px) { const T& x = *px; return 0 PRIV_HPPF_MAPL(PRIV_HSTORE_DSV_SIZE, FIELDS); } \
        static bool write(wpipe& p, const T* px) { const T& x = *px; return true PRIV_HPPF_MAPL(PRIV_HSTORE_DSV_WRITE, FIELDS); } \
      }; \
    template <> \
      struct store<const T*> { \
        typedef T SelfT; \
        static std::string storageName() { return #T; } \
        static ty::desc type() { ty::Struct::Fields fs; PRIV_HPPF_MAPL(PRIV_HSTORE_DSV_DEF_FIELD, FIELDS); return ty::record(fs); } \
        static size_t size(const T* px) { const T& x = *px; return 0 PRIV_HPPF_MAPL(PRIV_HSTORE_DSV_SIZE, FIELDS); } \
        static bool write(wpipe& p, const T* px) { const T& x = *px; return true PRIV_HPPF_MAPL(PRIV_HSTORE_DSV_WRITE, FIELDS); } \
      }; \
  }}
#define HSTORE_MAKE_FRIEND template <typename _> friend class hobbes::storage::store;

// store std::tuples
// (std::tuples don't have standard layout so we need to store them the hard way)
template <size_t i, size_t e, typename ... Ts>
  struct storeTuple {
    static size_t size(const std::tuple<Ts...>& t) {
      return store<typename std::tuple_element<i, std::tuple<Ts...>>::type>::size(std::get<i>(t)) +
             storeTuple<i+1, e, Ts...>::size(t);
    }
    static bool write(wpipe& p, const std::tuple<Ts...>& t) {
      return store<typename std::tuple_element<i, std::tuple<Ts...>>::type>::write(p, std::get<i>(t)) &&
             storeTuple<i+1, e, Ts...>::write(p, t);
    }
  };
template <size_t e, typename ... Ts>
  struct storeTuple<e, e, Ts...> {
    static size_t size(const std::tuple<Ts...>&) { return 0; }
    static bool write(wpipe&, const std::tuple<Ts...>&) { return true; }
  };
template <typename ... Ts>
  struct store< std::tuple<Ts...> > {
    static ty::desc type() { return storeStdLayoutTuple<tuple<Ts...>>::type(); }

    static size_t size(const std::tuple<Ts...>& t) {
      return storeTuple<0, sizeof...(Ts), Ts...>::size(t);
    }
    static bool write(wpipe& p, const std::tuple<Ts...>& t) {
      return storeTuple<0, sizeof...(Ts), Ts...>::write(p, t);
    }
  };

// store enumerations
template <typename T>
  struct store<T, typename tbool<T::is_hmeta_enum>::type> {
    static const bool can_memcpy = true;
    
    static ty::desc type()                      { return ty::enumdef(store<typename T::rep_t>::type(), T::meta()); }
    static size_t   size(const T&)              { return sizeof(typename T::rep_t); }
    static bool     write(wpipe& p, const T& x) { return p.write(reinterpret_cast<const uint8_t*>(&x), sizeof(x)); }
  };

// store variants
template <size_t i, size_t n, typename ... Ts>
  struct storeVariantDef {
    using H = typename nth<i, Ts...>::type;
    using Recurse = storeVariantDef<i + 1, n, Ts...>;

    static void ctorDefs(ty::Variant::Ctors* cs) {
      cs->push_back(ty::Variant::Ctor(".f" + hobbes::string::from(i), static_cast<int>(i), store<H>::type()));
      Recurse::ctorDefs(cs);
    }
    static ty::desc type() { ty::Variant::Ctors cs; ctorDefs(&cs); return ty::variant(cs); }
  };
template <size_t n, typename ... Ts>
  struct storeVariantDef<n, n, Ts...> {
    static void     ctorDefs(ty::Variant::Ctors*) { }
    static ty::desc type()                        { return ty::prim("void"); }
  };

template <size_t tag, typename T, typename M>
  struct variantGenSize {
    static size_t fn(T* vd, int) {
      return store<T>::size(*vd);
    }
  };
template <size_t tag, typename T, typename M>
  struct variantGenWrite {
    static bool fn(T* vd, wpipe* f) {
      return store<uint32_t>::write(*f, static_cast<uint32_t>(tag)) && store<T>::write(*f, *vd);
    }
  };
template <typename ... Ts>
  struct store<variant<Ts...>> : public storeVariantDef<0, sizeof...(Ts), Ts...> {
    static const bool can_memcpy = false;

    static size_t size(const variant<Ts...>& x) {
      return sizeof(uint32_t) + x.template apply<size_t, variantGenSize, void, int>(0);
    }

    static bool write(wpipe& p, const variant<Ts...>& x) {
      return x.template apply<bool, variantGenWrite, void, wpipe*>(&p);
    }
  };

// store variants with named constructors
struct descVariantF {
  ty::Variant::Ctors* ctors;
  descVariantF(ty::Variant::Ctors* ctors) : ctors(ctors) { }

  template <typename T>
    void ctor(const char* n, int id) {
      this->ctors->push_back(ty::Variant::Ctor(n, id, store<T>::type()));
    }
};

template <typename T>
  struct store<T, typename tbool<T::is_hmeta_variant>::type> {
    using VT = typename T::as_variant_type;
    static const bool can_memcpy = store<VT>::can_memcpy;

    static ty::desc type() {
      ty::Variant::Ctors cs;
      descVariantF f(&cs);
      T::meta(f);
      return ty::variant(cs);
    }

    static size_t size (const T& x)           { return store<VT>::size(*reinterpret_cast<const VT*>(&x)); }
    static bool   write(wpipe& p, const T& x) { return store<VT>::write(p, *reinterpret_cast<const VT*>(&x)); }
  };

// store recursive types
struct recursion {
  void* value;
  recursion(void* x) : value(x) { }
};

template <typename T>
  struct recursive {
    using value_type = T;
    value_type value;
    recursive(const value_type& x) : value(x) { }
  };

template <>
  struct store<recursion> {
    static ty::desc type() {
      return ty::var("x");
    }

    using RecSizeF = size_t (*)(const recursion &);
    static RecSizeF& sizeF() {
      thread_local RecSizeF fn = nullptr;
      return fn;
    }
    static size_t size(const recursion& x) {
      return sizeF()(x);
    }

    using RecWriteF = bool (*)(wpipe &, const recursion &);
    static RecWriteF& writeF() {
      thread_local RecWriteF fn = nullptr;
      return fn;
    }
    static bool write(wpipe& p, const recursion& x) {
      return writeF()(p, x);
    }
  };

template <typename T>
  struct store<recursive<T>> {
    static void encode(bytes*) {
      return ty::recursive("x", store<T>::type());
    }
    static size_t recSize(const recursion& x) {
      return size(*reinterpret_cast<const recursive<T>*>(x.value));
    }
    static size_t size(const recursive<T>& x) {
      using RSF = typename store<recursion>::RecSizeF;
      RSF sf = store<recursion>::sizeF();
      store<recursion>::sizeF() = &store<recursive<T>>::recSize;
      size_t r = store<T>::size(x.value);
      store<recursion>::sizeF() = sf;
      return r;
    }

    static bool recWrite(wpipe& p, const recursion& x) {
      return write(p, *reinterpret_cast<const recursive<T>*>(x.value));
    }
    static bool write(wpipe& p, const recursive<T>& x) {
      using RWF = typename store<recursion>::RecWriteF;
      RWF sf = store<recursion>::writeF();
      store<recursion>::writeF() = &store<recursive<T>>::recWrite;
      bool r = store<T>::write(p, x.value);
      store<recursion>::writeF() = sf;
      return r;
    }
  };

// store opaque type aliases
template <typename T>
  struct store<T, typename tbool<T::is_hmeta_alias>::type> {
    using RT = typename T::type;
    static const bool can_memcpy = store<RT>::can_memcpy;

    static ty::desc type ()                     { return ty::prim(T::name(), store<RT>::type()); ; }
    static size_t   size (const T& x)           { return store<RT>::size(x.value); }
    static bool     write(wpipe& p, const T& x) { return store<RT>::write(p, x.value); }
  };

// support values carrying field names (easier to record structs without making an explicit struct type)
template <typename F, typename T>
  struct namedValue {
    T value;
    namedValue(const T& v) : value(v) { }
  };

template <typename F, typename T>
  struct store<namedValue<F,T>> {
    static ty::desc type ()                                   { return store<T>::type(); }
    static size_t   size (const namedValue<F,T>& x)           { return store<T>::size(x.value); }
    static bool     write(wpipe& p, const namedValue<F,T>& x) { return store<T>::write(p, x.value); }
  };

#define HNAME(N,E) ::hobbes::storage::namedValue<PRIV_HPPF_TSTR(#N),decltype(E)>(E)

// allow inference of log statement names from payload types
using tynamehints = void (*)(std::vector<std::string> *);
template <typename T>
  struct nameAt {
    template <typename U, std::string (*P)()> struct HasStorageName { };
    template <typename U> static std::string is(const HasStorageName<U, &U::storageName>*) { return U::storageName(); }
    template <typename U> static std::string is(...)                                       { return ""; }
  };

template <typename T>
  struct storeNames {
    static void accum(std::vector<std::string>* ns) {
      std::string n = nameAt<T>::template is<store<T>>(0);
      if (!n.empty()) {
        ns->push_back(n);
      }
    }
  };

// make a function for describing store payload types
template <typename T>
  struct hstore_argl_name {
    static const bool isTuple = true;
    static void nameDesc(const char* prefix, size_t idx, char* buffer, size_t buflen) {
      snprintf(buffer, buflen, prefix, static_cast<unsigned long long>(idx));
    }
  };
template <typename F, typename T>
  struct hstore_argl_name<namedValue<F,T>> {
    static const bool isTuple = false;
    static void nameDesc(const char*, size_t, char* buffer, size_t buflen) {
      strncpy(buffer, F::str(), buflen);
    }
  };

template <typename ... Ts>
  struct hstore_payload_types {
    using head_type = unit;
    static const size_t count = 0;
    static const bool isTuple = true;
    static void fields(const char*,size_t,ty::Struct::Fields*) {}
    static void nameHints(std::vector<std::string>*) {}
  };
template <typename T, typename ... Ts>
  struct hstore_payload_types<T,Ts...> {
    using head_type = T;
    static const size_t count = 1 + hstore_payload_types<Ts...>::count;
    static const bool isTuple = hstore_argl_name<T>::isTuple && hstore_payload_types<Ts...>::isTuple;
    static void fields(const char* fmt, size_t f, ty::Struct::Fields* fs) {
      char fn[128];
      hstore_argl_name<T>::nameDesc(fmt, f, fn, sizeof(fn));
      fs->push_back(ty::Struct::Field(fn, -1, store<T>::type()));

      hstore_payload_types<Ts...>::fields(fmt, f+1, fs);
    }
    static void nameHints(std::vector<std::string>* ns) {
      storeNames<T>::accum(ns);
      hstore_payload_types<Ts...>::nameHints(ns);
    }
  };
template <typename ... Ts>
  hstore_payload_types<Ts...> makePayloadTypes(const Ts&...) {
    return hstore_payload_types<Ts...>();
  }

using tydescfn = void (*)(bytes *, std::string *);
template <typename TyList>
  void makeTyDescF(bytes* e, std::string* d) {
    ty::desc td;

    if (!TyList::isTuple || TyList::count > 1) {
      ty::Struct::Fields fs;
      TyList::fields(TyList::isTuple ? ".f%lld" : "field%lld", 0, &fs);
      td = ty::record(fs);
    } else if (TyList::count == 0) {
      td = ty::prim("unit");
    } else {
      td = store<typename TyList::head_type>::type();
    }

    if (e) {
      ty::encode(td, e);
    }
    if (d) {
      *d = ty::show(td);
    }
  }

template <uint32_t* X>
  uint32_t forceRegistration() { return *X; }
template <typename Group, Group* G, typename File, uint32_t Line, typename StmtName, size_t Flags, typename FormatStr, typename ArgTyList>
  struct StorageStatement {
    static uint32_t id;
    StorageStatement() { forceRegistration<&id>(); }
  };
template <typename Group, Group* G, typename File, uint32_t Line, typename StmtName, size_t Flags, typename FormatStr, typename ArgTyList>
  uint32_t StorageStatement<Group, G, File, Line, StmtName, Flags, FormatStr, ArgTyList>::id = G->allocateStorageStatement(File::str(), Line, StmtName::str(), Flags, FormatStr::str(), &makeTyDescF<ArgTyList>, &ArgTyList::nameHints);

// allow static registration of storage points
enum CommitMethod {
  AutoCommit = 0,
  ManualCommit
};

template <typename Name, CommitMethod cm>
struct StorageGroup {
  struct StmtData {
    tydescfn    tdesc;
    uint64_t    flags;
    std::string fmtstr;
    std::string file;
    uint32_t    line;
    uint32_t    id;
  };
  using StorageStatements = std::map<std::string, StmtData>;

  StorageStatements* statements;
  PipeQOS            qos;
  size_t             mempages;
  WaitPolicy         wp;
  bool               enabled;

  std::mutex                 mqmtx;
  int                        mqserver;
  static thread_local wpipe* pipe;
  static std::vector<ProcThread> pts;

  constexpr StorageGroup(size_t pagec, const PipeQOS qos) : StorageGroup(pagec, qos, Platform) {}
  constexpr StorageGroup(size_t pagec, const PipeQOS qos, const WaitPolicy wp)
    : statements(nullptr), qos(qos), mempages(pagec), wp(wp), enabled(true), mqserver(-1) {}

  ~StorageGroup() {
    delete this->statements;
    delete this->pipe;
  }

  void prepareMeta(bytes* meta) {
    if (!this->statements) return; // if nothing to record, nothing to prepare

    ty::w(HSTORE_VERSION, meta);
    ty::w(static_cast<int>(this->qos), meta);
    ty::w(static_cast<int>(cm), meta);

    // write the count of storage statements, then each statement's static data
    ty::w(static_cast<uint32_t>(this->statements->size()), meta);
    for (auto s : *this->statements) {
      ty::ws(s.first,         meta);
      ty::w (s.second.flags,  meta);
      ty::ws(s.second.fmtstr, meta);
      ty::ws(s.second.file,   meta);
      ty::w (s.second.line,   meta);
      ty::w (s.second.id,     meta);
      
      bytes td;
      s.second.tdesc(&td,0);
      ty::ws(td, meta);
    }
  }

  wpipe& out() {
    if (PRIV_HSTORE_LIKELY(this->pipe != 0)) {
      return *this->pipe;
    } else {
      std::lock_guard<std::mutex> mqguard(this->mqmtx);

      // allocate a shared memory queue for this group, register it with the group server
      bytes meta;
      prepareMeta(&meta);
      
      size_t pagesz = sysconf(_SC_PAGESIZE);
      size_t pagec  = 1 + (meta.size() / pagesz) + std::max<size_t>(this->mempages, 10);

      this->pipe =
        new wpipe(
          new writer(meta, sharedMemName(Name::str()), pagesz, pagec, wp),
          this->qos,
          /*if blocked 10ms*/ 10000000L,
          /*reconnect if needed*/
          [&](){
            std::lock_guard<std::mutex> mqguard(this->mqmtx);
            reconnectSHM(&this->mqserver, Name::str(), wp, pts);
          }
        );

      // only a queue that exists is one to register again on reconnecting (a
      // writer that could not be made throws, on every attempt)
      pts.push_back(thisProcThread());

      try {
        registerSHMAlloc(&this->mqserver, Name::str(), wp);
      } catch (...) {
        // unreliable mode can accept connection failures
        if (this->qos != Unreliable) {
          throw;
        }
      }
      return *this->pipe;
    }
  }

  inline void init() {
    out();
  }

  inline void commit() {
    out().commit();
  }

  inline void rollback() {
    out().rollback();
  }

  inline void enable() {
    this->enabled = true;
  }

  inline void disable() {
    this->enabled = false;
  }

  inline void reconnect() {
    std::lock_guard<std::mutex> mqguard(this->mqmtx);
    reconnectSHM(&this->mqserver, Name::str(), this->wp, pts);
  }

  // use the log statement name provided by the user (if applicable)
  // if the name is auto:N, then use either N or a name inferred from the type being logged
  // for auto-assigned names, append an incrementing counter if necessary to make the name unique
  static bool isAutoName(const std::string& x) {
    return x.substr(0, 5) == "auto:";
  }

  static std::string decideName(const std::string& x, tynamehints tnhints) {
    if (!isAutoName(x)) {
      return x;
    } else {
      std::string n;
      std::vector<std::string> ns;
      tnhints(&ns);
      if (ns.empty()) {
        n = x.substr(5);
      } else {
        std::ostringstream nss;
        nss << ns[0];
        for (size_t i = 1; i < ns.size(); ++i) {
          nss << "_" << ns[i];
        }
        n = nss.str();
      }
      return n;
    }
  }

  static std::string incrAutoName(const std::string& n) {
    std::ostringstream fnss;
    static std::map<std::string, std::atomic<size_t>*> ctrs;
    auto i = ctrs.find(n);
    if (i != ctrs.end()) {
      fnss << n << *i->second;
      ++*i->second;
    } else {
      fnss << n << "1";
      ctrs[n] = new std::atomic<size_t>(2);
    }
    return fnss.str();
  }

  uint32_t addStatement(const std::string& file, uint32_t line, const std::string& name, size_t flags, const std::string& fmtstr, tydescfn tdesc) {
    if (this->statements->find(name) != this->statements->end()) {
      std::cerr
        << "fatal error: duplicate log name in use (" << name << ")"
        << std::endl;

      exit(-1);
    }

    StmtData d;
    d.tdesc  = tdesc;
    d.flags  = flags;
    d.fmtstr = fmtstr;
    d.file   = file;
    d.line   = line;
    d.id     = static_cast<uint32_t>(this->statements->size());

    (*this->statements)[name] = d;
    return d.id;
  }

  uint32_t allocateStorageStatement(const std::string& file, uint32_t line, const std::string& namet, size_t flags, const std::string& fmtstr, tydescfn tdesc, tynamehints tnhints) {
    if (!this->statements) {
      this->statements = new StorageStatements();
    }
    
    auto name = decideName(namet, tnhints);
    auto s = this->statements->find(name);
    if (s != this->statements->end()) {
      // this statement has already been added
      // make sure that all identifying parameters are consistent
      bytes ety, xty;
      s->second.tdesc(&ety,0);
      tdesc(&xty,nullptr);
      if (ety != xty) {
        if (isAutoName(namet)) {
          return addStatement(file, line, incrAutoName(name), flags, fmtstr, tdesc);
        } else {
          std::string etd, xtd;
          s->second.tdesc(0,&etd);
          tdesc(nullptr,&xtd);

          std::cerr
            << "fatal error: incompatible types for store statement '" << name << "' between:\n"
            << "  " << s->second.file << ":" << s->second.line << " (" << xtd << ")\n"
            << "and\n"
            << "  " << file << ":" << line << " (" << etd << ")\n"
            << std::endl;

          exit(-1);
        }
      }

      if (s->second.fmtstr != fmtstr) {
        if (isAutoName(namet)) {
          return addStatement(file, line, incrAutoName(name), flags, fmtstr, tdesc);
        } else {
          std::cerr
            << "fatal error: incompatible format strings for store statement '" << name << "' between:\n"
            << "  " << s->second.file << ":" << s->second.line << " (" << s->second.fmtstr << ")\n"
            << "and\n"
            << "  " << file << ":" << line << " (" << fmtstr << ")\n"
            << std::endl;

          exit(-1);
        }
      }

      if (s->second.flags != flags) {
        if (isAutoName(namet)) {
          return addStatement(file, line, incrAutoName(name), flags, fmtstr, tdesc);
        } else {
          std::cerr
            << "fatal error: incompatible storage flags for store statement '" << name << "' between:\n"
            << "  " << s->second.file << ":" << s->second.line << " (" << s->second.flags << ")\n"
            << "and\n"
            << "  " << file << ":" << line << " (" << flags << ")\n"
            << std::endl;

          exit(-1);
        }
      }

      return s->second.id;
    }

    // this must be a new statement
    return addStatement(file, line, name, flags, fmtstr, tdesc);
  }
};
template <typename Name, CommitMethod cm>
  thread_local wpipe* StorageGroup<Name, cm>::pipe = nullptr;
template <typename Name, CommitMethod cm>
  std::vector<ProcThread> StorageGroup<Name, cm>::pts;

// write a storage statement with payload into a pipe
template <typename ... Ts>
  struct serialize_values {
    static size_t size(const Ts&...) { return 0; }
    static bool write(wpipe&, const Ts&...) { return true; }
  };
template <typename T, typename ... Ts>
  struct serialize_values<T, Ts...> {
    static size_t size(const T& x, const Ts&... xs) {
      return store<T>::size(x) + serialize_values<Ts...>::size(xs...);
    }
    static bool write(wpipe& p, const T& x, const Ts&... xs) {
      return store<T>::write(p, x) && serialize_values<Ts...>::write(p, xs...);
    }
  };

template <typename GName, typename ... Ts>
  inline bool write(StorageGroup<GName, AutoCommit>* g, uint32_t id, const Ts&... xs) {
    wpipe& p = g->out();
    if (!g->enabled) {
      return false;
    }
    if (!p.hasSpaceFor(sizeof(uint32_t) + serialize_values<Ts...>::size(xs...))) {
      g->commit();
    }
    return store<uint32_t>::write(p, id) &&
           serialize_values<Ts...>::write(p, xs...);
  }
template <typename GName, typename ... Ts>
  inline bool write(StorageGroup<GName, ManualCommit>* g, uint32_t id, const Ts&... xs) {
    wpipe& p = g->out();
    return g->enabled &&
           store<uint32_t>::write(p, id) &&
           serialize_values<Ts...>::write(p, xs...);
  }

// validate arity in log format strings (prevent format strings referring to payload variables that don't exist)
template <size_t N>
  static constexpr size_t readInt(const char (&fmt)[N], size_t i, size_t e, size_t n) {
    return (i == e) ? n : readInt(fmt, i+1, e, (n*10)+(fmt[i]-'0'));
  }

static constexpr size_t maxV(size_t x, size_t y) {
  return (x < y) ? y : x;
}

template <size_t N>
  static constexpr size_t maxVarRefS(const char (&fmt)[N], size_t i, size_t s, size_t vri, size_t maxvr) {
    return  (i >= N) ? maxvr
           :(s == 0) ? ((fmt[i] == '\\') ? maxVarRefS(fmt, i+2, 0, 0, maxvr)
                       :(fmt[i] == '$')  ? maxVarRefS(fmt, i+1, 1, i+1, maxvr)
                       :                   maxVarRefS(fmt, i+1, 0, 0,   maxvr))
           :           ((fmt[i] >= '0' && fmt[i] <= '9') ?
                           maxVarRefS(fmt, i+1, 1, vri, maxvr)
                         : maxVarRefS(fmt, i,   0, 0,   maxV(maxvr, 1+readInt(fmt, vri, i, 0))));
  }

template <size_t N>
  static constexpr size_t maxVarRef(const char (&fmt)[N]) {
    return maxVarRefS(fmt, 0, 0, 0, 0);
  }

// create statement groups
#define DECLARE_STORAGE_GROUP(NAME, cm)                     extern ::hobbes::storage::StorageGroup<PRIV_HPPF_TSTR(#NAME),cm> NAME
#define DEFINE_STORAGE_GROUP(NAME, pagec, qos, cm, ARGS...) ::hobbes::storage::StorageGroup<PRIV_HPPF_TSTR(#NAME),cm> NAME(pagec, qos, ## ARGS)

// record some data
#define APPLY_HSTORE_STMT(GROUP, NAME, FLAGS, FMTSTR, ARGS...) \
  ::hobbes::storage::write(&GROUP, ({static_assert(::hobbes::storage::maxVarRef(FMTSTR) <= decltype(::hobbes::storage::makePayloadTypes(ARGS))::count, "Log format string and payload arity mismatch"); ::hobbes::storage::StorageStatement<decltype(GROUP),&GROUP,PRIV_HPPF_TSTR(__FILE__),__LINE__,PRIV_HPPF_TSTR(#NAME),FLAGS,PRIV_HPPF_TSTR(FMTSTR),decltype(::hobbes::storage::makePayloadTypes(ARGS))>::id;}), ## ARGS)

#define HSTORE(GROUP, NAME, ARGS...)       APPLY_HSTORE_STMT(GROUP, NAME, 0,     "", ## ARGS)
#define HLOG(GROUP, NAME, FMTSTR, ARGS...) APPLY_HSTORE_STMT(GROUP, NAME, 1, FMTSTR, ## ARGS)

// run a process to read transaction data
struct statement {
  std::string name;
  uint64_t    flags = 0;
  std::string fmtstr;
  std::string file;
  uint32_t    line = 0;
  uint32_t    id = 0;
  bytes       type;

  inline bool isLog() const { return (this->flags & 1) == 1; }

  inline bool operator==(const statement& rhs) const {
    return this->name   == rhs.name   &&
           this->flags  == rhs.flags  &&
           this->fmtstr == rhs.fmtstr &&
           this->file   == rhs.file   &&
           this->line   == rhs.line   &&
           this->id     == rhs.id     &&
           this->type   == rhs.type;
  }
};
using statements = std::vector<statement>;

// the length of a string or byte block in the meta-data section comes out of
// the segment, and it sized the target before anything was read: a length
// near 2^64 was asked of resize() (a bad_alloc, or a very large allocation
// where memory is overcommitted) for a section that could never hold it. The
// copy itself was already bounded -- rs copies nothing when the range does
// not fit -- so a length the section cannot back now leaves an empty result
// the same way, rather than being allocated for first.
inline bool metaHas(const reader::MetaData& md, size_t o, size_t n) {
  return o <= md.second && n <= md.second - o;
}

inline size_t rs(const reader::MetaData& md, size_t o, size_t n, uint8_t* b) {
  if (metaHas(md, o, n)) {
    if (n > 0) {
      memcpy(b, md.first + o, n);
    }
    return o + n;
  } else {
    return md.second;
  }
}

template <typename T>
  size_t r(const reader::MetaData& md, size_t o, T* t) {
    return rs(md, o, sizeof(T), reinterpret_cast<uint8_t*>(t));
  }

inline size_t rs(const reader::MetaData& md, size_t o, std::string* s) {
  size_t n = 0;
  o = r(md, o, &n);
  if (!metaHas(md, o, n)) {
    return md.second;
  }
  s->resize(n);
  return rs(md, o, n, reinterpret_cast<uint8_t*>(s->data()));
}

inline size_t rs(const reader::MetaData& md, size_t o, bytes* s) {
  size_t n = 0;
  o = r(md, o, &n);
  if (!metaHas(md, o, n)) {
    return md.second;
  }
  s->resize(n);
  return rs(md, o, n, s->data());
}

// Read what a producer says of its session: how it is to be stored, and the
// statements that it logs.
//
// The description comes out of the producer's segment, so it is read as far
// as its bytes go and no further. One that ends before a field of a statement,
// or that counts more statements than its bytes can hold, is not a description
// of a session and is refused: a statement is never made out of bytes that
// are not there, and nothing is reserved for a count before it is known that
// the description can hold that many.
namespace descr {
[[noreturn]] inline void cutShort(const char* what) {
  throw std::runtime_error(std::string("The description of a storage session ends before ") + what);
}
template <typename T>
  size_t field(const reader::MetaData& md, size_t o, T* t, const char* what) {
    if (!metaHas(md, o, sizeof(T))) {
      cutShort(what);
    }
    memcpy(t, md.first + o, sizeof(T));
    return o + sizeof(T);
  }
template <typename S>
  size_t sized(const reader::MetaData& md, size_t o, S* s, const char* what) {
    size_t n = 0;
    o = field(md, o, &n, what);
    if (!metaHas(md, o, n)) {
      cutShort(what);
    }
    s->resize(n);
    if (n > 0) {
      memcpy(s->data(), md.first + o, n);
    }
    return o + n;
  }
}

inline void readSessionDescription(const reader::MetaData& md, int* qos, int* cm, statements* ss) {
  uint32_t hstoreVersion = 0;
  size_t o = r(md, 0, &hstoreVersion);
  if (hstoreVersion != HSTORE_VERSION) {
    throw std::runtime_error("Can't read storage data from incompatible process");
  }

  // read group flags/settings
  *qos = 0;
  *cm  = 0;
  o = descr::field(md, o, qos, "its settings");
  o = descr::field(md, o, cm,  "its settings");

  // read all storage statements
  // (each is at least the lengths of its four texts and its three numbers)
  uint32_t n = 0;
  o = descr::field(md, o, &n, "its count of statements");

  const size_t least = 4 * sizeof(size_t) + sizeof(uint64_t) + 2 * sizeof(uint32_t);
  if (n > (md.second - o) / least) {
    descr::cutShort("the statements that it counts");
  }

  ss->clear();
  ss->reserve(n);
  for (size_t i = 0; i < n; ++i) {
    statement s;
    o = descr::sized(md, o, &s.name,   "a statement's name");
    o = descr::field(md, o, &s.flags,  "a statement's flags");
    o = descr::sized(md, o, &s.fmtstr, "a statement's format");
    o = descr::sized(md, o, &s.file,   "a statement's file");
    o = descr::field(md, o, &s.line,   "a statement's line");
    o = descr::field(md, o, &s.id,     "a statement's number");
    o = descr::sized(md, o, &s.type,   "a statement's type");
    ss->push_back(s);
  }
}

class Transaction {
public:
  // a persistent transaction to retain log data between consumer sessions (if necessary)
  Transaction(std::string fname) : fd(-1), file_size(0), map_size(0), data(nullptr), data_size(nullptr), wi(0), ri(0) {
    for (char &i : fname) {
      switch (i) {
      case '/': case ':': case '[': case ']': i='_'; break;
      default: break;
      }
    }
    fname = "." + fname + ".txn";
    this->fd = ::open(fname.c_str(), O_RDWR | O_CREAT, S_IRUSR | S_IWUSR | S_IRGRP | S_IWGRP | S_IROTH | S_IWOTH);

    if (this->fd < 0) {
      throw std::runtime_error("Unable to open transaction persistence file: " + fname + " (" + std::string(strerror(errno)) + ")");
    }

    struct stat sb;
    if (::fstat(this->fd, &sb) < 0) {
      close(this->fd);
      throw std::runtime_error("Failed to stat transaction persistence file: " + fname + " (" + std::string(strerror(errno)) + ")");
    }
    // (if the file cannot be sized or mapped, the destructor will not run for
    // this object, so the descriptor is closed here rather than left open)
    try {
      truncMapFile(sb.st_size == 0 ? /*1MB*/1048576 : sb.st_size);
    } catch (...) {
      ::close(this->fd);
      throw;
    }
  }

  // (a persistent transaction lets go of its file. A reader's session makes
  // one, so each session that ended used to leave a descriptor and a mapping
  // of at least 10MB behind for as long as its process ran)
  ~Transaction() {
    if (this->fd >= 0) {
      // (a transaction that was made over a file has it mapped: the
      // constructor throws otherwise, and a mapping that cannot be replaced
      // is kept. 'data' is never MAP_FAILED)
      if (this->data != nullptr) {
        ::munmap(this->data - sizeof(size_t), this->map_size);
      }
      ::close(this->fd);
    }
  }
  Transaction(const Transaction&) = delete;
  Transaction& operator=(const Transaction&) = delete;

  // a non-persistent transaction over constant data (just used by remote consumers)
  Transaction(const uint8_t* d, size_t len) : fd(-1), file_size(len), map_size(len), data(const_cast<uint8_t*>(d)), data_size(nullptr), wi(len), ri(0) {
    this->data_size = &this->map_size;
  }

  bool canRead(size_t x) const {
    // ri+x (rather than x <= wi-ri) would overflow and wrap back below wi
    // when x is huge -- notably when a caller has cast a negative, untrusted
    // count to size_t (STRFR-433920). ri is always <= wi here: it only
    // advances via skip(), which callers may only invoke after a canRead()
    // that already bounded the advance.
    //
    // The bound is this object's own count of the bytes that it has read in
    // (wi), not the size word at *data_size. For a persistent transaction
    // that word is the start of a file named for the queue and mapped
    // shared, so every other Transaction made for that name stores to it as
    // well, as can anything else that can write the file. Held to it, a
    // reader was left with a size below its read position when another one
    // cleared its transaction: the subtraction wrapped and any length passed.
    return x <= (this->wi - this->ri);
  }

  const uint8_t* ptr() const {
    return this->data + this->ri;
  }

  void skip(size_t d) {
    this->ri += d;
  }

  // Returns the value, not a pointer into the stream. The cursor sits wherever
  // the preceding fields left it, so a T* formed from it is only as aligned as
  // that offset happened to be, and reading through such a pointer is
  // undefined -- it faults outright on targets that require alignment, and
  // sanitizers report it on the ones that do not. Copying the bytes out has
  // the same cost here and cannot be misused that way.
  //
  // The caller still bounds the read itself: canRead(sizeof(T)) first, as the
  // dispatch loops in bin/hog/session.C do.
  template <typename T>
    T read() {
      static_assert(std::is_trivially_copyable<T>::value,
                    "Transaction::read copies raw bytes out of the stream");
      T v;
      memcpy(&v, ptr(), sizeof(T));
      skip(sizeof(T));
      return v;
    }

  // (this object's own count, for the same reason as in canRead)
  size_t size() const {
    return this->wi;
  }

  void clear() {
    *this->data_size = 0;
    this->wi = 0;
    this->ri = 0;
  }

  bool readToCompletion(rpipe& p, size_t timeoutNS, const std::function<void()>& timeoutF) {
    static const size_t blockSize = 1024;

    // 'data' starts one size word into the file (see truncMapFile), so that
    // word counts against the file too. 'wi' is the sum of the producer's page
    // byte counts and need not be a multiple of blockSize: without the word, a
    // block starting 1025..1031 bytes before the end of the file was let
    // through and ran up to 7 bytes past it -- a SIGBUS, or a write into the
    // next mapping where the file fills its own (each 10MB)
    if (sizeof(size_t) + this->wi + blockSize > this->file_size) {
      truncMapFile(this->file_size + /*1MB*/1048576);
    }

    uint8_t txnFlag = 0;
    this->wi += p.read(this->data + this->wi, blockSize, &txnFlag, timeoutNS, timeoutF);
    *this->data_size = this->wi;

    switch (txnFlag) {
    case PRIV_HSTORE_PAGE_STATE_ROLLBACK:
      clear();
      return false;
    case PRIV_HSTORE_PAGE_STATE_COMMIT: {
      return true;
    }
    default:
      return false;
    }
  }
private:
  int    fd;
  size_t file_size;
  size_t map_size;

  uint8_t* data;
  size_t*  data_size;
  size_t   wi;
  size_t   ri;

  // Grows the file to 'sz' bytes and maps it. If this throws, the object's
  // own state is as it was before the call: the mapping that it had (if any)
  // is still in place, and 'file_size' and 'map_size' still describe it, so
  // what was read in can still be read and the next call tries again from the
  // same state. The file itself may have grown all the same (when it was
  // sized but could not be mapped): 'file_size' is then less than the file's
  // length, which does no harm, as only the first 'file_size' bytes are used
  // and the next call sizes the file over the same range again.
  // (The new mapping used to replace the old one before it was known to have
  // been made, which left 'data' as MAP_FAILED over a size already counted.)
  void truncMapFile(size_t sz) {
    off_t dsz = sz - this->file_size;
    int r = ::posix_fallocate(this->fd, this->file_size, dsz);
    if (r != 0) {
      if (r == ENOSPC) {
        throw std::runtime_error("Failed to expand transaction persistence file (no space available)");
      } else {
        throw std::runtime_error("Failed to expand transaction persistence file");
      }
    }

    if (sz > this->map_size) {
      size_t msz = align<size_t>(sz, /*10MB*/10485760);
      void*  m   = mmap(nullptr, msz, PROT_READ | PROT_WRITE, MAP_SHARED | MAP_POPULATE, this->fd, 0);
      if (m == MAP_FAILED) {
        throw std::runtime_error("Failed to map transaction persistence file");
      }
      if (this->data != nullptr) { ::munmap(this->data-sizeof(size_t), this->map_size); }

      this->map_size  = msz;
      this->data      = reinterpret_cast<uint8_t*>(m);
      this->data_size = reinterpret_cast<size_t*>(this->data);
      this->data      += sizeof(size_t);
    }
    this->file_size = sz;
  }
};

[[noreturn]] inline void runReadProcessWithTimeout(const QueueConnection& qc, const WaitPolicy wp, const std::function<std::function<void(Transaction&)>(PipeQOS, CommitMethod, const statements&)>& initF, size_t timeoutNS, const std::function<void(const reader&)>& userTimeoutF) {
  Transaction txn(qc.shmname);
  reader      rd(qc, wp);
  rpipe       p(&rd);

  // initialize
  reader::MetaData md = rd.meta();

  int qos=0, cm=0;
  statements ss;
  readSessionDescription(md, &qos, &cm, &ss);

  auto txnF = initF(static_cast<PipeQOS>(qos), static_cast<CommitMethod>(cm), ss);

  auto timeoutF = [&rd, userTimeoutF]() {
    userTimeoutF(rd);
  };

  // read transactions and call back into user code
  while (true) {
    if (txn.readToCompletion(p, timeoutNS, timeoutF)) {
      txnF(txn);
      txn.clear();
    }
  }
}

[[noreturn]] inline void runReadProcess(const QueueConnection& qc, const WaitPolicy wp, const std::function<std::function<void(Transaction&)>(PipeQOS, CommitMethod, const statements&)>& initF) {
  runReadProcessWithTimeout(qc, wp, initF, 0, [](const reader&){});
}

}}

#endif
