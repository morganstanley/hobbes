/*
 * net : structured communication between processes
 *
 *   use DEFINE_NET_CLIENT(T, C) to create a type T to send/receive through the commands in C
 *     each tuple in C is written (N, T, E) where
 *       N is a name for a member function in T to mediate the network command
 *       T is a C++ _function type_ (the type we expect N to have)
 *       E is a constant string expression to evaluate in the remote process
 *
 */

#ifndef HOBBES_HNET_H_INCLUDED
#define HOBBES_HNET_H_INCLUDED

#include <algorithm>
#include <vector>
#include <queue>
#include <functional>
#include <string>
#include <sstream>
#include <tuple>
#include <type_traits>
#include <map>
#include <stdexcept>

#include <cstring>
#include <fcntl.h>
#include <netdb.h>
#include <netinet/in.h>
#include <sys/ioctl.h>
#include <sys/socket.h>
#include <sys/types.h>
#include <sys/un.h>
#include <unistd.h>

// types with static reflection info (for reflective structs, variants, etc)
#include "reflect.H"
// authenticating to a net REPL listener (NetREPLSharedSecret, custom mechanisms)
#include "netauth.H"

namespace hobbes { namespace net {

#define HNET_VERSION     static_cast<uint32_t>(0x00010000)
#define HNET_AUTH_VERSION static_cast<uint32_t>(0x00010001)
#define HNET_CMD_DEFEXPR static_cast<uint8_t>(0)
#define HNET_CMD_INVOKE  static_cast<uint8_t>(2)
#define HNET_RESULT_FAIL 0

// after an authenticated handshake the server answers with one status byte, so
// that a wrong or missing secret is reported when the session is opened rather
// than surfacing later as an unexplained EOF (or a SIGPIPE) on the first call
#define HNET_AUTH_ACCEPTED static_cast<uint8_t>(1)
#define HNET_AUTH_REJECTED static_cast<uint8_t>(0)

// where the platform has it, keep a write to a peer that has gone away from
// raising SIGPIPE; the failed send is reported as an exception instead
#if defined(MSG_NOSIGNAL)
#define HNET_SEND_FLAGS MSG_NOSIGNAL
#else
#define HNET_SEND_FLAGS 0
#endif

using bytes = std::vector<uint8_t>;

// Keep the negotiated record state with the client. Plain descriptors still
// work with the header-only serializers and carry no record state.
struct NetREPLSocket {
  NetREPLSocket(int fd) : fd(fd) {}
  // Older custom io<T> specializations take an int. They remain usable on
  // plain connections and must accept NetREPLSocket to use protected ones.
  operator int() const {
    if (records) throw std::runtime_error("This net REPL codec requires a plain socket");
    return fd;
  }
  int fd;
  std::unique_ptr<NetREPLRecordStream> records;
  mutable bool failed = false;
};

inline void failProtectedSocket(const NetREPLSocket& socket) {
  if (socket.records && !socket.failed) {
    socket.failed = true;
    const int error = errno;
    shutdown(socket.fd, SHUT_RDWR);
    errno = error;
  }
}

inline ssize_t readSocket(const NetREPLSocket& socket, void* data, size_t size) {
  if (socket.failed) throw std::runtime_error("Protected net REPL session has failed");
  if (!socket.records) {
    return recv(socket.fd, data, size, 0);
  }
  try {
    return socket.records->read(socket.fd, data, size, 0);
  } catch (...) {
    failProtectedSocket(socket);
    throw;
  }
}

inline void sendSocketBytes(int socket, const void* data, size_t sz) {
  const auto* d = static_cast<const char*>(data);
  size_t i = 0;
  while (i < sz) {
    ssize_t c = ::send(socket, d + i, sz - i, HNET_SEND_FLAGS);
    if (c < 0) {
      throw std::runtime_error("Couldn't write to socket: " + std::string(strerror(errno)));
    }
    i += c;
  }
}

inline void sendData(const NetREPLSocket& socket, const uint8_t* data, size_t size) {
  if (socket.failed) throw std::runtime_error("Protected net REPL session has failed");
  if (!socket.records) {
    sendSocketBytes(socket.fd, data, size);
    return;
  }
  try {
    while (size != 0) {
      const size_t n = std::min(size, maxNetREPLRecordPlaintextBytes);
      const auto frame = socket.records->seal(reinterpret_cast<const char*>(data), n);
      sendSocketBytes(socket.fd, frame.data(), frame.size());
      data += n;
      size -= n;
    }
  } catch (...) {
    failProtectedSocket(socket);
    throw;
  }
}

inline void sendString(const NetREPLSocket& socket, const std::string& s) {
  size_t n = s.size();
  sendData(socket, reinterpret_cast<const uint8_t*>(&n), sizeof(n));
  sendData(socket, reinterpret_cast<const uint8_t*>(s.data()), n);
}

inline void sendBytes(const NetREPLSocket& socket, const bytes& x) {
  size_t n = x.size();
  sendData(socket, reinterpret_cast<const uint8_t*>(&n), sizeof(n));
  if (n > 0) {
    sendData(socket, &x[0], n);
  }
}

inline void recvData(const NetREPLSocket& socket, uint8_t* d, size_t sz) {
  size_t i = 0;
  while (i < sz) {
    ssize_t di = readSocket(socket, d + i, sz - i);

    if (di < 0) {
      if (errno != EINTR) {
        failProtectedSocket(socket);
        throw std::runtime_error("Couldn't read socket: " + std::string(strerror(errno)));
      }
    } else if (di == 0) {
      failProtectedSocket(socket);
      throw std::runtime_error("Remote process closed session prematurely");
    } else {
      i += di;
    }
  }
}

template <typename Container>
inline void recvSizedBytes(const NetREPLSocket& socket, Container* x) {
  size_t n = 0;
  recvData(socket, reinterpret_cast<uint8_t*>(&n), sizeof(n));

  x->clear();
  while (x->size() < n) {
    const size_t offset = x->size();
    const size_t chunk = std::min(n - offset, maxNetREPLRecordPlaintextBytes);
    x->resize(offset + chunk);
    recvData(socket, reinterpret_cast<uint8_t*>(&(*x)[offset]), chunk);
  }
}

inline void recvString(const NetREPLSocket& socket, std::string* x) {
  recvSizedBytes(socket, x);
}

inline void setBlockingBit(int socket, bool block) {
  int f = fcntl(socket, F_GETFL, 0);
  if (f == -1) f = 0;
  fcntl(socket, F_SETFL, block ? (f & (~O_NONBLOCK)) : (f | O_NONBLOCK));
}

inline size_t recvDataPartial(const NetREPLSocket& socket, uint8_t* d, size_t sz) {
  if (sz == 0) return 0;
  ssize_t di = readSocket(socket, d, sz);

  if (di == 0) {
    failProtectedSocket(socket);
    throw std::runtime_error("Remote process closed session prematurely");
  } else if (di < 0) {
    if (errno == EAGAIN || errno == EWOULDBLOCK || errno == EINTR) {
      return 0;
    } else {
      failProtectedSocket(socket);
      throw std::runtime_error("Couldn't read socket: " + std::string(strerror(errno)));
    }
  }
  return static_cast<size_t>(di);
}

// The length of a string or vector arrives before the data behind it, and a
// peer can claim a length it will never send. So a claimed length is an upper
// bound, not a size to allocate: what is read into grows as the data arrives,
// by at most this many bytes at a time.
constexpr size_t maxClaimedLengthStepBytes = maxNetREPLRecordPlaintextBytes;

// how many values of a type may be asked of a container at all (and no count
// past this can have its bytes counted without wrapping)
template <typename Container>
inline void checkClaimedCount(const Container& x, size_t n) {
  if (n > x.max_size()) {
    throw std::length_error("Remote process sent an impossible length");
  }
}

// how many more elements to make room for, of 'n' claimed, in a container
// that has 'have' of them: at least one, and no more than a step's worth
template <typename T>
inline size_t claimedLengthStep(size_t have, size_t n) {
  return std::min(n - have, std::max<size_t>(1, maxClaimedLengthStepBytes / sizeof(T)));
}

// how to receive the bytes of several T at once (see below, with the codecs that it depends on)
template <typename T, typename P = void>
  struct recvRun;

// Whether a value of a type is sent as no bytes at all: unit is, and so is a
// pair, a tuple, a struct, an alias or a fixed-length array of nothing but
// such types. Every other type is sent as a byte at least (a variant has its
// tag, and a string, a vector and a map their count).
template <typename T, typename P = void>
  struct sentAsNoBytes : std::false_type { };
template <>
  struct sentAsNoBytes<unit> : std::true_type { };
template <typename U, typename V>
  struct sentAsNoBytes<std::pair<U,V>> : std::integral_constant<bool, sentAsNoBytes<U>::value && sentAsNoBytes<V>::value> { };
template <typename T, size_t N>
  struct sentAsNoBytes<T[N]> : sentAsNoBytes<T> { };
template <typename ... Fs>
  struct sentAsNoBytes<tuple<Fs...>> : std::conjunction<sentAsNoBytes<Fs>...> { };
template <typename T>
  struct sentAsNoBytes<T, typename tbool<T::is_hmeta_struct>::type> : sentAsNoBytes<typename T::as_tuple_type> { };
template <typename T>
  struct sentAsNoBytes<T, typename tbool<T::is_hmeta_alias>::type> : sentAsNoBytes<typename T::type> { };

// The elements of a vector or a map are read one at a time as they arrive,
// so that what a peer is given room for is what it has sent. Elements that
// are sent as no bytes never have to arrive: their count is all that a peer
// sends of them, and it is held to what one step makes room for.
template <typename T>
inline void checkClaimedCountOf(size_t n) {
  if (sentAsNoBytes<T>::value && n > std::max<size_t>(1, maxClaimedLengthStepBytes / sizeof(T))) {
    throw std::length_error("Remote process sent a count of values of no size that is past what is read at a time");
  }
}

// read 'n' values of a mem-copyable type into a string or vector
template <typename Container>
inline void recvSized(const NetREPLSocket& socket, size_t n, Container* x) {
  using T = typename Container::value_type;
  checkClaimedCount(*x, n);
  x->clear();
  while (x->size() < n) {
    const size_t have = x->size();
    const size_t step = claimedLengthStep<T>(have, n);
    x->resize(have + step);
    recvRun<T>::whole(socket, reinterpret_cast<uint8_t*>(&(*x)[have]), sizeof(T) * step);
  }
}

// the same for a socket that is not waited on: read what there is of 'n'
// values, of which 'bytesRead' bytes have been read into 'x' so far, and say
// whether that is all of them
template <typename Container>
inline bool recvSizedPartial(const NetREPLSocket& socket, size_t n, size_t* bytesRead, Container* x) {
  using T = typename Container::value_type;
  const size_t byteLen = sizeof(T) * n;
  if (*bytesRead >= byteLen) {
    return true;
  }
  if (*bytesRead == sizeof(T) * x->size()) {
    // everything there is room for has arrived, so the peer has backed its
    // claim that far: make room for some more
    x->resize(x->size() + claimedLengthStep<T>(x->size(), n));
  }
  auto* buf = reinterpret_cast<uint8_t*>(&(*x)[0]);
  *bytesRead += recvRun<T>::partial(socket, buf + *bytesRead, sizeof(T) * x->size() - *bytesRead);
  return *bytesRead == byteLen;
}

// socket connection and session initiation
struct RPCDef {
  RPCDef(uint32_t id = 0, const std::string& expr = "", const bytes& willPut = bytes(), const bytes& willGet = bytes()) :
    id(id), expr(expr), willPut(willPut), willGet(willGet)
  {
  }

  uint32_t    id;      // how will this RPC be identified?
  std::string expr;    // what expression will be applied for this RPC on the remote side?
  bytes       willPut; // what type will be sent?
  bytes       willGet; // what type will be received?
};
using RPCDefs = std::vector<RPCDef>;

// Send the RPC definitions only after the connection's mode is established.
inline void defineRPCs(const NetREPLSocket& s, const RPCDefs& rpcds) {
  for (const auto& rpcd : rpcds) {
    auto defCmd = HNET_CMD_DEFEXPR;
    sendData(s, &defCmd, sizeof(defCmd));
    sendData(s, reinterpret_cast<const uint8_t*>(&rpcd.id), sizeof(rpcd.id));
    sendString(s, rpcd.expr);
    sendBytes(s, rpcd.willPut);
    sendBytes(s, rpcd.willGet);

    uint8_t result = HNET_RESULT_FAIL;
    recvData(s, &result, sizeof(result));
    if (result == HNET_RESULT_FAIL) {
      std::string err;
      recvString(s, &err);
      std::ostringstream m;
      m << "While trying to define '" << rpcd.expr << "' with id=" << rpcd.id << ": " << err << std::flush;
      throw std::runtime_error(m.str());
    }
  }
}

inline NetREPLSocket openNetREPLSocket(int fd, const NetREPLClientAuthenticator* auth,
                                      const std::string& peer = std::string()) {
  NetREPLSocket socket(fd);
  if (auth == nullptr) {
    const auto version = HNET_VERSION;
    sendData(socket, reinterpret_cast<const uint8_t*>(&version), sizeof(version));
  } else if (auto protector = authenticateSessionWithRecords(fd, *auth, peer)) {
    socket.records.reset(new NetREPLRecordStream(std::move(protector)));
  }
  return socket;
}

inline NetREPLSocket initClientSocket(int fd, const RPCDefs& rpcds,
                                     const NetREPLClientAuthenticator* auth = nullptr) {
  try {
    auto socket = openNetREPLSocket(fd, auth);
    defineRPCs(socket, rpcds);
    return socket;
  } catch (...) {
    ::close(fd);
    throw;
  }
}

inline int initSessionImpl(int fd, const RPCDefs& rpcds, const NetREPLClientAuthenticator* auth) {
  if (auth != nullptr) {
    // The fd-only API cannot keep any negotiated record state.
    authenticateSession(fd, *auth);
    defineRPCs(fd, rpcds);
  } else {
    defineRPCs(openNetREPLSocket(fd, nullptr), rpcds);
  }
  return fd;
}

inline int initSession(int fd, const RPCDefs& rpcds) {
  return initSessionImpl(fd, rpcds, nullptr);
}

inline int initSession(int fd, const RPCDefs& rpcds, const NetREPLClientAuthenticator& auth) {
  return initSessionImpl(fd, rpcds, &auth);
}

inline addrinfo* lookupAddrInfo(const std::string& host, const std::string& port) {
  struct addrinfo  h;
  memset(&h, 0, sizeof(h));
  h.ai_family   = AF_UNSPEC;
  h.ai_socktype = SOCK_STREAM;
  const bool isServer = host.empty();
  const char* hostname = isServer ? nullptr : host.c_str();
  const char* service = port.empty() ? nullptr : port.c_str();
  assert(!(hostname == nullptr && service == nullptr));
  if (isServer) {
    h.ai_flags = AI_PASSIVE;
  }

  struct addrinfo* addrs = nullptr;
  switch (getaddrinfo(hostname, service, &h, &addrs)) {
  case 0:              return addrs;
  case EAI_ADDRFAMILY: throw std::runtime_error("Cannot make socket connection to " + host + ":" + port);
  case EAI_AGAIN:      throw std::runtime_error(host + ":" + port + " is temporarily unavailable");
  case EAI_FAIL:       throw std::runtime_error("Failed to resolve hostname: " + host);
  case EAI_SYSTEM:     throw std::runtime_error("Error while trying to resolve " + host + ":" + port + " (" + std::string(strerror(errno)) + ")");
  case EAI_NONAME:     throw std::runtime_error("Failed to resolve " + host + ":" + port);
  case EAI_SERVICE:    throw std::runtime_error("Failed to resolve service: " + port);
  default:             throw std::runtime_error("Unknown error while trying to resolve " + host + ":" + port);
  }
  return nullptr;
}

inline int makeConnection(const std::string& localAddr, const std::string& host, const std::string& port) {
  struct addrinfo* localAddrs = localAddr.empty() ? nullptr : lookupAddrInfo(localAddr, "");
  struct addrinfo* addrs      = nullptr;
  try {
    addrs = lookupAddrInfo(host, port);
  } catch (...) {
    // (the local address list is not left behind when the host does not resolve)
    if (localAddrs != nullptr) { freeaddrinfo(localAddrs); }
    throw;
  }

  for (auto *p = addrs; p != nullptr; p = p->ai_next) {
    int s = socket(p->ai_family, p->ai_socktype, p->ai_protocol);
    if (s == -1) continue;

    auto *la = localAddrs;
    for (; la != nullptr; la = la->ai_next) {
      if (la->ai_family == p->ai_family && la->ai_socktype == p->ai_socktype && la->ai_protocol == p->ai_protocol) {
        if (bind(s, la->ai_addr, la->ai_addrlen) != -1) {
          break;
        }
      }
    }
    if (la == nullptr && localAddrs != nullptr) {
      // no local address could be bound: the socket is closed before the next
      // address is tried (it used to be left open), and the reason that the
      // bind failed is kept for the error raised below
      int bindErrno = errno;
      close(s);
      errno = bindErrno;
      continue;
    }

    if (connect(s, p->ai_addr, p->ai_addrlen) == -1) {
      close(s);
    } else {
      freeaddrinfo(addrs);
      if (localAddrs != nullptr) { freeaddrinfo(localAddrs); }
      return s;
    }
  }

  std::string e = "Cannot connect to " + host + ":" + port + " (" + std::string(strerror(errno)) + ")";
  freeaddrinfo(addrs);
  if (localAddrs != nullptr) { freeaddrinfo(localAddrs); }
  throw std::runtime_error(e);
}

inline int makeConnection(const std::string& host, const std::string& port) {
  return makeConnection("", host, port);
}

inline int makeConnection(const std::string& localAddr, const std::string& host, size_t port) {
  std::ostringstream ss;
  ss << port;
  return makeConnection(localAddr, host, ss.str());
}

inline int makeConnection(const std::string& host, size_t port) {
  return makeConnection("", host, port);
}

inline int makeConnection(const std::string& hostport) {
  auto p = hostport.find(':');
  if (p == std::string::npos) {
    throw std::runtime_error("Failed to determine port: " + hostport);
  } else {
    return makeConnection(hostport.substr(0, p), hostport.substr(p + 1, hostport.size()));
  }
}

/*****************************
 *
 * io<T> : the main interface for type-directed network serialization/deserialization
 *
 *****************************/
template <typename T, typename P = void>
  struct io {
  };

// primitive serialization
#define PRIV_HNET_DEFINE_PRIMTYS(T, n) \
  template <> \
    struct io<T> { \
      static const bool can_memcpy = true; \
      static ty::desc    type()                   { return ty::prim(n); } \
      static void        write(const NetREPLSocket& s, const T& x) { sendData(s, reinterpret_cast<const uint8_t*>(&x), sizeof(x)); } \
      static void        read(const NetREPLSocket& s, T* x)        { recvData(s, reinterpret_cast<uint8_t*>(x), sizeof(T)); } \
      \
      typedef uint8_t async_read_state; \
      static void prepare(uint8_t* o) { *o = 0; } \
      static bool accum(const NetREPLSocket& s, uint8_t* o, T* x) { *o += recvDataPartial(s, reinterpret_cast<uint8_t*>(x) + *o, sizeof(T) - *o); return *o == sizeof(T); } \
    }
PRIV_HNET_DEFINE_PRIMTYS(uint8_t,  "byte");
PRIV_HNET_DEFINE_PRIMTYS(char,     "char");
PRIV_HNET_DEFINE_PRIMTYS(int16_t,  "short");
PRIV_HNET_DEFINE_PRIMTYS(uint16_t, "short");
PRIV_HNET_DEFINE_PRIMTYS(int32_t,  "int");
PRIV_HNET_DEFINE_PRIMTYS(uint32_t, "int");
PRIV_HNET_DEFINE_PRIMTYS(int64_t,  "long");
PRIV_HNET_DEFINE_PRIMTYS(uint64_t, "long");
#if defined(__APPLE__) && defined(__MACH__)
PRIV_HNET_DEFINE_PRIMTYS(size_t,   "long");
#endif
PRIV_HNET_DEFINE_PRIMTYS(float,    "float");
PRIV_HNET_DEFINE_PRIMTYS(double,   "double");

// The value of a bool on the wire is the low bit of its byte. That is the only
// bit hobbes defines, so a well-behaved server can send a byte with others set,
// whereas C++ takes a bool to be 0 or 1 and compiles code that depends on it (a
// plain if/else can become an index by the byte). The bytes are therefore
// received into a buffer of our own and only their low bits reach 'd', also when
// the read fails part way. With 'wait' this takes all 'n' bytes, without it just
// those that have arrived so far, and the result is the number taken.
inline size_t recvBools(const NetREPLSocket& s, uint8_t* d, size_t n, bool wait) {
  uint8_t buf[1024];
  size_t  got = 0;
  while (got < n) {
    const size_t want = std::min(n - got, sizeof(buf));
    size_t       k    = want;
    if (wait) {
      recvData(s, buf, want);
    } else {
      k = recvDataPartial(s, buf, want);
    }
    for (size_t i = 0; i < k; ++i) {
      buf[i] &= 1;
    }
    memcpy(d + got, buf, k);
    got += k;
    if (k < want) {
      break;
    }
  }
  return got;
}

template <>
  struct io<bool> {
    static const bool can_memcpy = false;
    using bool_type = bool;

    static ty::desc type()                                       { return ty::prim("bool"); }
    static void     write(const NetREPLSocket& s, const bool& x) { sendData(s, reinterpret_cast<const uint8_t*>(&x), sizeof(x)); }
    static void     read (const NetREPLSocket& s, bool* x)       { recvBools(s, reinterpret_cast<uint8_t*>(x), sizeof(bool), true); }

    using async_read_state = uint8_t;
    static void prepare(uint8_t* o) { *o = 0; }
    static bool accum(const NetREPLSocket& s, uint8_t* o, bool* x) { *o += recvBools(s, reinterpret_cast<uint8_t*>(x) + *o, sizeof(bool) - *o, false); return *o == sizeof(bool); }
  };

// How to receive the bytes of several T at once, where T is mem-copyable or is
// a bool in memory as well as on the wire (such as an alias for bool). A codec
// marks the second kind by naming its own T as 'bool_type'. (The name is what
// keeps a codec that derives from such a one out of it: the 'bool_type' that it
// inherits is some other type, and its elements go on being read by it.)
template <typename T, typename P>
  struct recvRun {
    static const bool bools = false;
    static void   whole  (const NetREPLSocket& s, uint8_t* d, size_t n) { recvData(s, d, n); }
    static size_t partial(const NetREPLSocket& s, uint8_t* d, size_t n) { return recvDataPartial(s, d, n); }
  };
template <typename T>
  struct recvRun<T, typename tbool<std::is_same<typename io<T>::bool_type, T>::value>::type> {
    static const bool bools = true;
    static void   whole  (const NetREPLSocket& s, uint8_t* d, size_t n) { recvBools(s, d, n, true); }
    static size_t partial(const NetREPLSocket& s, uint8_t* d, size_t n) { return recvBools(s, d, n, false); }
  };

// support unit
template <>
  struct io<unit> {
    static const bool can_memcpy = false;

    static ty::desc type()                  { return ty::prim("unit"); }
    static void     write(const NetREPLSocket&, const unit&) { }
    static void     read (const NetREPLSocket&, unit*)       { }

    using async_read_state = uint8_t;
    static void prepare(uint8_t*) {}
    static bool accum(const NetREPLSocket&, uint8_t*, unit*) { return true; }
  };

// support enumerations
template <typename T>
  struct io<T, typename tbool<T::is_hmeta_enum>::type> {
    static const bool can_memcpy = !std::is_same<typename T::rep_t, bool>::value;
    using bool_type = typename TIfF<can_memcpy, void, T>::type;

    static ty::desc type()                   { return ty::enumdef(io<typename T::rep_t>::type(), T::meta()); }
    static void     write(const NetREPLSocket& s, const T& x) { io<typename T::rep_t>::write(s, static_cast<typename T::rep_t>(x.value)); }
    static void     read(const NetREPLSocket& s, T* x)        { io<typename T::rep_t>::read(s, reinterpret_cast<typename T::rep_t*>(&x->value)); }

    using async_read_state = uint8_t;
    static void prepare(uint8_t* o) { *o = 0; }
    static bool accum(const NetREPLSocket& s, uint8_t* o, T* x) { *o += recvRun<T>::partial(s, reinterpret_cast<uint8_t*>(x) + *o, sizeof(typename T::rep_t) - *o); return *o == sizeof(typename T::rep_t); }
  };

// support variants
template <size_t i, size_t n, typename ... Ts>
  struct descVariantTy {
    using H = typename nth<i, Ts...>::type;
    using Recurse = descVariantTy<i + 1, n, Ts...>;

    static void ctorDefs(ty::Variant::Ctors* cs) {
      std::ostringstream fn;
      fn << ".f" << i;
      cs->push_back(ty::Variant::Ctor(fn.str(), static_cast<int>(i), io<H>::type()));
    }
    static ty::desc type() {
      ty::Variant::Ctors cs;
      ctorDefs(&cs);
      Recurse::ctorDefs(&cs);
      return ty::variant(cs);
    }
  };
template <size_t n, typename ... Ts>
  struct descVariantTy<n, n, Ts...> {
    static void ctorDefs(ty::Variant::Ctors*) { }
    static ty::desc type()   { return ty::prim("void"); }
  };
template <size_t tag, typename T, typename M>
  struct variantGenWrite {
    static void fn(T* vd, const NetREPLSocket& s) {
      io<T>::write(s, *vd);
    }
  };
template <size_t tag, typename T, typename M>
  struct variantGenRead {
    static void fn(T* vd, const NetREPLSocket& s) {
      io<T>::read(s, vd);
    }
  };
template <typename T>
  struct AsyncStateOf {
    using type = typename io<T>::async_read_state;
  };
template <size_t tag, typename T, typename M>
  struct variantAsyncInit {
    static void fn(T*, void* rs) {
      using RSType = typename io<T>::async_read_state;
      io<T>::prepare(reinterpret_cast<RSType*>(rs));
    }
  };
template <size_t tag, typename T, typename M>
  struct variantAsyncAccum {
    static bool fn(T* p, const NetREPLSocket& s, void* rs) {
      using RSType = typename io<T>::async_read_state;
      return io<T>::accum(s, reinterpret_cast<RSType*>(rs), p);
    }
  };
template <typename ... Ctors>
  struct io<variant<Ctors...>> {
    static const bool can_memcpy = false;

    static ty::desc type() { return descVariantTy<0, sizeof...(Ctors), Ctors...>::type(); }

    static void write(const NetREPLSocket& s, const variant<Ctors...>& x) {
      io<uint32_t>::write(s, x.unsafeTag());
      x.template apply<void, variantGenWrite, void, const NetREPLSocket&>(s);
    }
    // the tag is received outside of the variant being read into: it may
    // never arrive whole, or may name no constructor, and until its payload
    // has replaced the old one, the variant is still what it was (and will be
    // destroyed as that if the read fails)
    static void read(const NetREPLSocket& s, variant<Ctors...>* x) {
      uint32_t tag = 0;
      io<uint32_t>::read(s, &tag);
      x->unsafeReset(tag);
      variantApp<void, variantGenRead, void, tuple<Ctors...>, const NetREPLSocket&>::apply(tag, x->unsafePayload(), s);
    }

    using TagState = typename io<uint32_t>::async_read_state;
    using PayloadSAsTuple = typename fmap<AsyncStateOf, tuple<Ctors...>>::type;
    using PayloadState = typename toVariant<PayloadSAsTuple>::type;

    struct async_read_state {
      bool         readTag;
      TagState     tagState;
      uint32_t     tag;
      PayloadState payloadState;
    };
    static void prepare(async_read_state* o) {
      o->readTag = true;
      o->tag     = 0;
      io<uint32_t>::prepare(&o->tagState);
    }
    static bool accum(const NetREPLSocket& s, async_read_state* o, variant<Ctors...>* x) {
      if (o->readTag) {
        // as in 'read', the tag accumulates outside of the variant (and of
        // the payload state, a variant too) until it can select their payloads
        if (!io<uint32_t>::accum(s, &o->tagState, &o->tag)) {
          return false;
        }
        x->unsafeReset(o->tag);
        o->payloadState.unsafeReset(o->tag);
        variantApp<void, variantAsyncInit, void, tuple<Ctors...>, void*>::apply(o->tag, x->unsafePayload(), o->payloadState.unsafePayload());
        o->readTag = false;
      }
      return variantApp<bool, variantAsyncAccum, void, tuple<Ctors...>, const NetREPLSocket&, void*>::apply(x->unsafeTag(), x->unsafePayload(), s, o->payloadState.unsafePayload());
    }
  };

// support variants with named constructors
struct descVariantF {
  ty::Variant::Ctors* ctors;
  descVariantF(ty::Variant::Ctors* ctors) : ctors(ctors) { }

  template <typename T>
    void ctor(const char* n, int id) {
      this->ctors->push_back(ty::Variant::Ctor(n, id, io<T>::type()));
    }
};
template <typename T>
  struct io<T, typename tbool<T::is_hmeta_variant>::type> {
    using VT = typename T::as_variant_type;
    static const bool can_memcpy = io<VT>::can_memcpy;

    static ty::desc type() {
      ty::Variant::Ctors cs;
      descVariantF f(&cs);
      T::meta(f);
      return ty::variant(cs);
    }

    static void write(const NetREPLSocket& s, const T& x) { io<VT>::write(s, *reinterpret_cast<const VT*>(&x)); }
    static void read (const NetREPLSocket& s, T* x)       { io<VT>::read(s, reinterpret_cast<VT*>(x)); }

    using async_read_state = typename io<VT>::async_read_state;
    static void prepare(async_read_state* o)            { io<VT>::prepare(o); }
    static bool accum(const NetREPLSocket& s, async_read_state* o, T* x) { return io<VT>::accum(s, o, reinterpret_cast<VT*>(x)); }
  };

// support pairs
template <typename U, typename V>
  struct io<std::pair<U,V>> {
    static const bool can_memcpy = false;

    static ty::desc type() { return ty::tup(-1, io<U>::type(), -1, io<V>::type()); }

    static void write(const NetREPLSocket& s, const std::pair<U,V>& p) {
      io<U>::write(s, p.first);
      io<V>::write(s, p.second);
    }
    static void read(const NetREPLSocket& s, std::pair<U,V>* p) {
      io<U>::read(s, &p->first);
      io<V>::read(s, &p->second);
    }

    // async reading of pairs
    struct async_read_state {
      using Ustate = typename io<U>::async_read_state;
      using Vstate = typename io<V>::async_read_state;

      bool   readFirst;
      Ustate fstState;
      Vstate sndState;
    };

    static void prepare(async_read_state* o) {
      o->readFirst = true;
      io<U>::prepare(&o->fstState);
      io<V>::prepare(&o->sndState);
    }

    static bool accum(const NetREPLSocket& s, async_read_state* o, std::pair<U, V>* x) {
      if (o->readFirst) {
        if (!io<U>::accum(s, &o->fstState, &x->first)) {
          return false;
        }
        o->readFirst = false;
      }
      return io<V>::accum(s, &o->sndState, &x->second);
    }
  };

// support fixed-length array of mem-copyable type (or of bool)
template <typename T, size_t N>
  struct FixedArrTyDesc {
    static ty::desc type() { return ty::array(io<T>::type(), ty::nat(N)); }
  };

template <typename T, size_t N>
  struct FixedArrMemcpyReadWrite {
    static const bool can_memcpy = false;

    static void read(const NetREPLSocket& s, T (*x)[N]) { recvRun<T>::whole(s, reinterpret_cast<uint8_t*>(x), sizeof(T) * N); }
    static void write(const NetREPLSocket& s, const T (&x)[N]) { sendData(s, reinterpret_cast<const uint8_t*>(x), sizeof(T) * N); }

    struct async_read_state {
      size_t bytesRead;
    };

    static void prepare(async_read_state* o) {
      o->bytesRead = 0;
    }

    static bool accum(const NetREPLSocket& s, async_read_state* o, T (*x)[N]) {
      const auto len = sizeof(T) * N;
      if (o->bytesRead < len) {
        auto* buf = reinterpret_cast<uint8_t*>(&((*x)[0]));
        o->bytesRead += recvRun<T>::partial(s, buf + o->bytesRead, len - o->bytesRead);
      }
      return o->bytesRead >= len;
    }
  };

template <typename T, size_t N>
  struct FixedArrIterReadWrite {
    static const bool can_memcpy = false;

    static void read(const NetREPLSocket& s, T (*x)[N]) {
      for (size_t i = 0; i < N; ++i) {
        io<T>::read(s, &(*x)[i]);
      }
    }

    static void write(const NetREPLSocket& s, const T (&x)[N]) {
      for (size_t i = 0; i < N; ++i) {
        io<T>::write(s, x[i]);
      }
    }

    struct async_read_state {
      using ElemS = typename io<T>::async_read_state;

      size_t idx;
      ElemS  elemS;
    };

    static void prepare(async_read_state* o) {
      o->idx = 0;
      io<T>::prepare(&o->elemS);
    }

    static bool accum(const NetREPLSocket& s, async_read_state* o, T (*x)[N]) {
      // (a state that has read all N is complete, and is never read into again)
      if (o->idx < N && io<T>::accum(s, &o->elemS, &(*x)[o->idx])) {
        ++o->idx;
        io<T>::prepare(&o->elemS);
      }
      return o->idx >= N;
    }
  };

template <typename T, size_t N>
struct io<T[N], typename tbool<io<T>::can_memcpy || recvRun<T>::bools>::type> : FixedArrTyDesc<T, N>, FixedArrMemcpyReadWrite<T, N> {};

template <typename T, size_t N>
struct io<T[N], typename tbool<!io<T>::can_memcpy && !recvRun<T>::bools>::type> : FixedArrTyDesc<T, N>, FixedArrIterReadWrite<T, N> {};

// support vectors of mem-copyable type (or of bool)
template <typename T>
  struct io<std::vector<T>, typename tbool<io<T>::can_memcpy || recvRun<T>::bools>::type> {
    static const bool can_memcpy = false;
    static ty::desc type() { return ty::array(io<T>::type()); }
    static void write(const NetREPLSocket& s, const std::vector<T>& x) { size_t n = x.size(); io<size_t>::write(s, n); if (n > 0) sendData(s, reinterpret_cast<const uint8_t*>(&x[0]), sizeof(T) * n); }
    static void read(const NetREPLSocket& s, std::vector<T>* x) { size_t n = 0; io<size_t>::read(s, &n); recvSized(s, n, x); }

    // async reading of mem-copyable vectors
    struct async_read_state {
      using LenS = io<size_t>::async_read_state;

      bool   readLen;
      LenS   lenS;
      size_t bytesRead;
      size_t len;       // how many values the peer said will come
    };

    static void prepare(async_read_state* o) {
      o->readLen = true;
      o->bytesRead = 0;
      o->len = 0;
      io<size_t>::prepare(&o->lenS);
    }

    static bool accum(const NetREPLSocket& s, async_read_state* o, std::vector<T>* x) {
      if (o->readLen) {
        if (io<size_t>::accum(s, &o->lenS, &o->len)) {
          checkClaimedCount(*x, o->len);
          x->clear();
          o->bytesRead = 0;
          o->readLen   = false;
        }
        return !o->readLen && o->len == 0;
      } else {
        return recvSizedPartial(s, o->len, &o->bytesRead, x);
      }
    }
  };

template <typename T>
  struct io<std::vector<T>, typename tbool<!io<T>::can_memcpy && !recvRun<T>::bools>::type> {
    static const bool can_memcpy = false;
    static ty::desc type() { return ty::array(io<T>::type()); }
    static void write(const NetREPLSocket& s, const std::vector<T>& x) {
      size_t n = x.size();
      io<size_t>::write(s, n);
      for (size_t i = 0; i < n; ++i) {
        io<T>::write(s, x[i]);
      }
    }
    static void read(const NetREPLSocket& s, std::vector<T>* x) {
      size_t n = 0;
      io<size_t>::read(s, &n);
      checkClaimedCount(*x, n);
      checkClaimedCountOf<T>(n);
      // an element at a time, as each arrives (not n of them on the peer's word)
      x->clear();
      for (size_t i = 0; i < n; ++i) {
        x->emplace_back();
        io<T>::read(s, &x->back());
      }
    }

    // async reading of vectors
    struct async_read_state {
      using LenS = io<size_t>::async_read_state;
      using ElemS = typename io<T>::async_read_state;

      bool   readLen;
      LenS   lenS;
      size_t len;       // how many elements the peer said will come
      size_t idx;       // how many of them have been read
      ElemS  elemS;
    };

    static void prepare(async_read_state* o) {
      o->readLen = true;
      o->len = 0;
      o->idx = 0;
      io<size_t>::prepare(&o->lenS);
    }

    static bool accum(const NetREPLSocket& s, async_read_state* o, std::vector<T>* x) {
      if (o->readLen) {
        if (io<size_t>::accum(s, &o->lenS, &o->len)) {
          checkClaimedCount(*x, o->len);
          checkClaimedCountOf<T>(o->len);
          x->clear();
          o->idx     = 0;
          o->readLen = false;
          io<T>::prepare(&o->elemS);
        }
      } else if (o->idx < o->len) {
        // an element at a time, as each arrives (not 'len' of them on the
        // peer's word); and a state that has read them all is complete, and
        // is never read into again
        if (x->size() == o->idx) {
          x->emplace_back();
        }
        if (io<T>::accum(s, &o->elemS, &(*x)[o->idx])) {
          ++o->idx;
          io<T>::prepare(&o->elemS);
        }
      }
      return !o->readLen && o->idx >= o->len;
    }
  };

// support maps (as if vectors of pairs)
template <typename K, typename T>
  struct io<std::map<K,T>> {
    static const bool can_memcpy = false;
    static ty::desc type() { return io<std::vector<std::pair<K,T>>>::type(); }
    static void write(const NetREPLSocket& s, const std::map<K,T>& x) {
      size_t n = x.size();
      io<size_t>::write(s, n);
      for (const auto& xp : x) {
        io<K>::write(s, xp.first);
        io<T>::write(s, xp.second);
      }
    }
    static void read(const NetREPLSocket& s, std::map<K,T>* x) {
      size_t n = 0;
      io<size_t>::read(s, &n);
      checkClaimedCountOf<std::pair<K,T>>(n);
      // (what is read is the map that was sent, whatever the map held before)
      x->clear();
      for (size_t i = 0; i < n; ++i) {
        K k;
        io<K>::read(s, &k);
        T t;
        io<T>::read(s, &t);
        (*x)[k] = t;
      }
    }

    using LenS = io<size_t>::async_read_state;
    using KS = typename io<K>::async_read_state;
    using TS = typename io<T>::async_read_state;
    enum class ReadS : uint8_t { LenS, KS, TS };

    struct async_read_state {
      ReadS   readS;
      LenS    lenS;
      size_t  len;
      KS      kS;
      K       k;
      TS      tS;
      T       t;
    };
    static void prepare(async_read_state* o) {
      o->readS = ReadS::LenS;
      io<size_t>::prepare(&o->lenS);
    }
    // each pair is read into a key and a value that hold nothing of the pair
    // before it, as the fresh ones that read makes for each pair do
    static void beginPair(async_read_state* o) {
      o->k = K();
      o->t = T();
      o->readS = ReadS::KS;
      io<K>::prepare(&o->kS);
    }
    static bool accum(const NetREPLSocket& s, async_read_state* o, std::map<K,T>* x) {
      // (a state that has read every pair is complete, and reads no more)
      if (o->readS != ReadS::LenS && o->len == 0) {
        return true;
      }
      switch (o->readS) {
      case ReadS::LenS:
        if (io<size_t>::accum(s, &o->lenS, &o->len)) {
          checkClaimedCountOf<std::pair<K,T>>(o->len);
          x->clear();
          beginPair(o);
        }
        break;
      case ReadS::KS:
        if (io<K>::accum(s, &o->kS, &o->k)) {
          o->readS = ReadS::TS;
          io<T>::prepare(&o->tS);
        }
        break;
      case ReadS::TS:
        if (io<T>::accum(s, &o->tS, &o->t)) {
          // (as read does: of two pairs with one key, the later is kept)
          (*x)[o->k] = o->t;
          --o->len;
          beginPair(o);
        }
        break;
      }
      return o->readS != ReadS::LenS && o->len == 0;
    }
  };

// support strings (but const char* can only be sent, not received)
template <>
  struct io<const char*> {
    static const bool can_memcpy = false;
    static ty::desc type() { return ty::array(io<char>::type()); }
    static void write(const NetREPLSocket& s, const char* x) { size_t n = strlen(x); io<size_t>::write(s, n); sendData(s, reinterpret_cast<const uint8_t*>(x), n); }
  };
template <>
  struct io<std::string> {
    static const bool can_memcpy = false;
    static ty::desc type() { return ty::array(io<char>::type()); }
    static void write(const NetREPLSocket& s, const std::string& x) { io<size_t>::write(s, x.size()); sendData(s, reinterpret_cast<const uint8_t*>(&x[0]), x.size()); }
    static void read(const NetREPLSocket& s, std::string* x) { recvString(s, x); }

    // async reading of strings
    struct async_read_state {
      using LenS = io<size_t>::async_read_state;

      bool   readLen;
      LenS   lenS;
      size_t bytesRead;
      size_t byteLen;
    };

    static void prepare(async_read_state* o) {
      o->readLen = true;
      o->bytesRead = 0;
      o->byteLen = 0;
      io<size_t>::prepare(&o->lenS);
    }

    static bool accum(const NetREPLSocket& s, async_read_state* o, std::string* x) {
      if (o->readLen) {
        if (io<size_t>::accum(s, &o->lenS, &o->byteLen)) {
          checkClaimedCount(*x, o->byteLen);
          x->clear();
          o->bytesRead = 0;
          o->readLen = false;
        }
        return !o->readLen && o->byteLen == 0;
      } else {
        return recvSizedPartial(s, o->byteLen, &o->bytesRead, x);
      }
    }
  };

// support tuples
template <size_t i, size_t n, typename ... Fs>
  struct tupInd {
    using H = typename nth<i, Fs...>::type;
    using TT = tuple<Fs...>;
    using offs = typename TT::offs;
    using Recurse = tupInd<i + 1, n, Fs...>;

    static void accFields(ty::Struct::Fields* fs) {
      std::ostringstream ss;
      ss << ".f" << i;
      fs->push_back(ty::Struct::Field(ss.str(), -1, io<H>::type()));
      Recurse::accFields(fs);
    }
    static ty::desc type() { ty::Struct::Fields fs; accFields(&fs); return ty::record(fs); }

    static void write(const NetREPLSocket& s, const tuple<Fs...>& x) { io<H>::write(s,   x.template at<i>()); Recurse::write(s, x); }
    static void read (const NetREPLSocket& s, tuple<Fs...>*       x) { io<H>::read (s, &x->template at<i>()); Recurse::read(s, x); }
  };
template <size_t n, typename ... Fs>
  struct tupInd<n, n, Fs...> {
    static void accFields(ty::Struct::Fields*) { }
    static ty::desc type() { return ty::prim("unit"); }

    static void write(const NetREPLSocket&, const tuple<Fs...>&) { }
    static void read (const NetREPLSocket&, tuple<Fs...>*      ) { }
  };
template <size_t tag, typename T, typename M>
  struct tupAsyncInit {
    static void fn(T*, void* rs) {
      using RSType = typename io<T>::async_read_state;
      new (rs) RSType();
      io<T>::prepare(reinterpret_cast<RSType*>(rs));
    }
  };
template <size_t tag, typename S, typename Tup>
  struct tupAsyncAcc {
    static bool fn(S* rs, const NetREPLSocket& s, Tup* x) {
      return io<typename tupType<tag, Tup>::type>::accum(s, rs, &x->template at<tag>());
    }
  };

template <typename ... Fs>
  struct io<tuple<Fs...>> {
    static const bool can_memcpy = false;
    static ty::desc type()                          { return tupInd<0, sizeof...(Fs), Fs...>::type(); }
    static void write(const NetREPLSocket& s, const tuple<Fs...>& x) { tupInd<0, sizeof...(Fs), Fs...>::write(s, x); }
    static void read (const NetREPLSocket& s, tuple<Fs...>* x)       { tupInd<0, sizeof...(Fs), Fs...>::read (s, x); }

    using SAsTuple = typename fmap<AsyncStateOf, tuple<Fs...>>::type;
    using async_read_state = typename toVariant<SAsTuple>::type;

    static void prepare(async_read_state* o) {
      o->unsafeTag() = 0;
      variantApp<void, tupAsyncInit, void, tuple<Fs...>, void*>::apply(o->unsafeTag(), o->unsafePayload(), o->unsafePayload());
    }
    static bool accum(const NetREPLSocket& s, async_read_state* o, tuple<Fs...>* x) {
      while (o->template apply<bool, tupAsyncAcc, tuple<Fs...>, const NetREPLSocket&, tuple<Fs...>*>(s, x)) {
        if (o->unsafeTag() == sizeof...(Fs)-1) {
          return true;
        }
        ++o->unsafeTag();
        variantApp<void, tupAsyncInit, void, tuple<Fs...>, void*>::apply(o->unsafeTag(), o->unsafePayload(), o->unsafePayload());
      }
      return false;
    }
  };

// support reflective structs
struct defStructF {
  ty::Struct::Fields* fs;
  defStructF(ty::Struct::Fields* fs) : fs(fs) { }

  template <typename T>
    void visit(const char* fname) {
      this->fs->push_back(ty::Struct::Field(fname, -1, io<T>::type()));
    }
};

template <typename T>
  struct io<T, typename tbool<T::is_hmeta_struct>::type> {
    static const bool can_memcpy = false;
    static ty::desc type() { ty::Struct::Fields fs; defStructF df(&fs); T::meta(df); return ty::record(fs); }

    using TT = typename T::as_tuple_type;
    static void write(const NetREPLSocket& s, const T& x) { io<TT>::write(s, *reinterpret_cast<const TT*>(&x)); }
    static void read (const NetREPLSocket& s, T* x)       { io<TT>::read (s, reinterpret_cast<TT*>(x)); }

    using async_read_state = typename io<TT>::async_read_state;
    static void prepare(async_read_state* o) { io<TT>::prepare(o); }
    static bool accum(const NetREPLSocket& s, async_read_state* o, T* x) { return io<TT>::accum(s, o, reinterpret_cast<TT*>(x)); }
  };

// sequence serialization
template <typename ... Ts>
  struct oSeq {
    static const size_t count = 0;
    static void write(const NetREPLSocket&, const Ts&...) { }
  };
template <typename T, typename ... Ts>
  struct oSeq<T, Ts...> {
    static const size_t count = 1 + oSeq<Ts...>::count;

    static void write(const NetREPLSocket& socket, const T& x, const Ts&... xs) {
      io<T>::write(socket, x);
      oSeq<Ts...>::write(socket, xs...);
    }
  };

// support opaque type aliases
template <typename T>
  struct io<T, typename tbool<T::is_hmeta_alias>::type> {
    using RT = typename T::type;
    static const bool can_memcpy = io<RT>::can_memcpy;
    using bool_type = typename TIfF<recvRun<RT>::bools, T, void>::type;

    static ty::desc type()                   { return ty::prim(T::name(), io<RT>::type()); }
    static void     write(const NetREPLSocket& s, const T& x) { io<RT>::write(s, x.value); }
    static void     read (const NetREPLSocket& s, T* x)       { io<RT>::read (s, &x->value); }

    using async_read_state = typename io<RT>::async_read_state;
    static void prepare(async_read_state* o)            { io<RT>::prepare(o); }
    static bool accum(const NetREPLSocket& s, async_read_state* o, T* x) { return io<typename T::type>::accum(s, o, &x->value); }
  };

/*****************************
 *
 * RPC interfaces coordinating queries against remote processes
 *
 *****************************/

// convert C++ compile-time types to hobbes type descriptions
template <typename F>
  struct RPCTyDef {
  };
template <typename R, typename ... Args>
  struct RPCTyDef<R(Args...)> {
    static bytes inputType()  { return ty::encoding(io<tuple<Args...>>::type()); }
    static bytes outputType() { return ty::encoding(io<R>::type()); }
  };
template <typename ... Args>
  struct RPCTyDef<void(Args...)> {
    static bytes inputType()  { return ty::encoding(io<tuple<Args...>>::type()); }
    static bytes outputType() { return ty::encoding(ty::prim("unit")); }
  };

template <typename... Args>
inline void sendInvocation(const NetREPLSocket& socket, uint32_t exprid, const Args&... args) {
  try {
    io<uint8_t>::write(socket, HNET_CMD_INVOKE);
    io<uint32_t>::write(socket, exprid);
    oSeq<Args...>::write(socket, args...);
  } catch (...) {
    failProtectedSocket(socket);
    throw;
  }
}

// Asynchronous clients switch to blocking writes, then poll for replies.
template <typename... Args>
inline void sendAsyncInvocation(const NetREPLSocket& socket, uint32_t exprid, const Args&... args) {
  setBlockingBit(socket.fd, true);
  try {
    sendInvocation(socket, exprid, args...);
  } catch (...) {
    setBlockingBit(socket.fd, false);
    throw;
  }
  setBlockingBit(socket.fd, false);
}

// Preserve direct RPCFunc/AsyncRPCFunc callers that pass a plain fd by
// pointer. The reference follows the descriptor if its owner replaces it.
class RPCSocketRef {
public:
  RPCSocketRef(NetREPLSocket* socket) : socket(socket) {}
  RPCSocketRef(int* fd) : fd(fd) {}

  const NetREPLSocket& get(NetREPLSocket& plain) const {
    if (socket) return *socket;
    plain.fd = *fd;
    return plain;
  }

private:
  NetREPLSocket* socket = nullptr;
  int* fd = nullptr;
};

// synchronous request/reply
template <typename F>
  struct RPCFunc {
  };
template <typename R, typename ... Args>
  struct RPCFunc<R(Args...)> {
    RPCFunc(RPCSocketRef socket, uint32_t exprid) : socket(socket), exprid(exprid) { }

    R operator()(const Args&... args) {
      NetREPLSocket plain(-1);
      const auto& s = this->socket.get(plain);

      sendInvocation(s, this->exprid, args...);

      R result;
      try {
        io<R>::read(s, &result);
      } catch (...) {
        failProtectedSocket(s);
        throw;
      }
      return result;
    }
  private:
    RPCSocketRef socket;
    uint32_t     exprid;
  };
template <typename ... Args>
  struct RPCFunc<void(Args...)> {
    RPCFunc(RPCSocketRef socket, uint32_t exprid) : socket(socket), exprid(exprid) { }

    void operator()(const Args&... args) {
      NetREPLSocket plain(-1);
      const auto& s = this->socket.get(plain);

      sendInvocation(s, this->exprid, args...);
    }
  private:
    RPCSocketRef socket;
    uint32_t     exprid;
  };

#define PRIV_HNET_CLIENT_MAKE_EXPRID(n, _, __) , exprID_##n
#define PRIV_HNET_CLIENT_MAKE_RPCDEF(n, t, e) result.push_back(::hobbes::net::RPCDef(static_cast<uint32_t>(exprID_##n), e, ::hobbes::net::RPCTyDef<t>::inputType(), ::hobbes::net::RPCTyDef<t>::outputType()));
#define PRIV_HNET_CLIENT_INIT_RPCFUNC(n, t, _) , n(&this->s, static_cast<uint32_t>(exprID_##n))
#define PRIV_HNET_CLIENT_MAKE_RPCFUNC(n, t, _) ::hobbes::net::RPCFunc<t> n;

#define DEFINE_NET_CLIENT(T, C...) \
  class T { \
  private: \
    ::hobbes::net::NetREPLSocket s; \
  public: \
    T(int fd) : s(::hobbes::net::initClientSocket(fd, makeRPCDefs())) PRIV_HPPF_MAP(PRIV_HNET_CLIENT_INIT_RPCFUNC, C) { } \
    T(int fd, const ::hobbes::net::NetREPLClientAuthenticator& auth) : s(::hobbes::net::initClientSocket(fd, makeRPCDefs(), &auth)) PRIV_HPPF_MAP(PRIV_HNET_CLIENT_INIT_RPCFUNC, C) { } \
    T(const std::string& host, size_t port) : T(::hobbes::net::makeConnection(host, port)) { } \
    T(const std::string& host, size_t port, const ::hobbes::net::NetREPLClientAuthenticator& auth) : T(::hobbes::net::makeConnection(host, port), auth) { } \
    T(const std::string& host, const std::string& port) : T(::hobbes::net::makeConnection(host, port)) { } \
    T(const std::string& host, const std::string& port, const ::hobbes::net::NetREPLClientAuthenticator& auth) : T(::hobbes::net::makeConnection(host, port), auth) { } \
    T(const std::string& localAddr, const std::string& host, size_t port) : T(::hobbes::net::makeConnection(localAddr, host, port)) { } \
    T(const std::string& localAddr, const std::string& host, size_t port, const ::hobbes::net::NetREPLClientAuthenticator& auth) : T(::hobbes::net::makeConnection(localAddr, host, port), auth) { } \
    T(const std::string& localAddr, const std::string& host, const std::string& port) : T(::hobbes::net::makeConnection(localAddr, host, port)) { } \
    T(const std::string& localAddr, const std::string& host, const std::string& port, const ::hobbes::net::NetREPLClientAuthenticator& auth) : T(::hobbes::net::makeConnection(localAddr, host, port), auth) { } \
    T(const std::string& hostport) : T(::hobbes::net::makeConnection(hostport)) { } \
    T(const std::string& hostport, const ::hobbes::net::NetREPLClientAuthenticator& auth) : T(::hobbes::net::makeConnection(hostport), auth) { } \
    virtual ~T() { closeC(); } \
    int fd() const { return this->s.fd; } \
    void reconnect(int fd) { closeC(); this->s = ::hobbes::net::initClientSocket(fd, makeRPCDefs()); } \
    void reconnect(int fd, const ::hobbes::net::NetREPLClientAuthenticator& auth) { closeC(); this->s = ::hobbes::net::initClientSocket(fd, makeRPCDefs(), &auth); } \
    void reconnect(const std::string& host, size_t port) { reconnect(::hobbes::net::makeConnection(host, port)); } \
    void reconnect(const std::string& host, size_t port, const ::hobbes::net::NetREPLClientAuthenticator& auth) { reconnect(::hobbes::net::makeConnection(host, port), auth); } \
    void reconnect(const std::string& host, const std::string& port) { reconnect(::hobbes::net::makeConnection(host, port)); } \
    void reconnect(const std::string& host, const std::string& port, const ::hobbes::net::NetREPLClientAuthenticator& auth) { reconnect(::hobbes::net::makeConnection(host, port), auth); } \
    void reconnect(const std::string& localAddr, const std::string& host, size_t port) { reconnect(::hobbes::net::makeConnection(localAddr, host, port)); } \
    void reconnect(const std::string& localAddr, const std::string& host, size_t port, const ::hobbes::net::NetREPLClientAuthenticator& auth) { reconnect(::hobbes::net::makeConnection(localAddr, host, port), auth); } \
    void reconnect(const std::string& localAddr, const std::string& host, const std::string& port) { reconnect(::hobbes::net::makeConnection(localAddr, host, port)); } \
    void reconnect(const std::string& localAddr, const std::string& host, const std::string& port, const ::hobbes::net::NetREPLClientAuthenticator& auth) { reconnect(::hobbes::net::makeConnection(localAddr, host, port), auth); } \
    void reconnect(const std::string& hostport) { reconnect(::hobbes::net::makeConnection(hostport)); } \
    void reconnect(const std::string& hostport, const ::hobbes::net::NetREPLClientAuthenticator& auth) { reconnect(::hobbes::net::makeConnection(hostport), auth); } \
    \
    PRIV_HPPF_MAP(PRIV_HNET_CLIENT_MAKE_RPCFUNC, C) \
  private: \
    enum ExprIDs { \
      NullExpr = 0 \
      PRIV_HPPF_MAP(PRIV_HNET_CLIENT_MAKE_EXPRID, C) \
    }; \
    static ::hobbes::net::RPCDefs makeRPCDefs() { \
      ::hobbes::net::RPCDefs result; \
      PRIV_HPPF_MAP(PRIV_HNET_CLIENT_MAKE_RPCDEF, C) \
      return result; \
    } \
    void closeC() { \
      if (this->s.fd != -1) ::close(this->s.fd); \
      this->s = ::hobbes::net::NetREPLSocket(-1); \
    } \
  };

// asynchronous request/reply
struct AsyncReader {
  virtual bool readAndFinish() = 0;
  virtual void reset() {}
  virtual ~AsyncReader() = default;
};
struct AsyncScheduler {
  virtual void enqueue(AsyncReader*) = 0;

  // the reader at the front of the queue has read its reply and is about to
  // run its continuation: take it off the queue.
  //
  // A scheduler that keeps a queue must do that here, and must not also take
  // the reader off when readAndFinish() returns true: by then the
  // continuation has run, and may have stepped the scheduler itself. (Only a
  // scheduler with no queue of its own has nothing to do. One written before
  // there was a dequeue(), which still pops on true, works as it did as long
  // as no continuation throws or steps it.)
  virtual void dequeue() { }

  virtual ~AsyncScheduler() = default;
};

template <typename F>
  struct AsyncRPCFunc {
  };
template <typename R, typename ... Args>
  struct AsyncRPCFunc<R(Args...)> : public AsyncReader {
    using K = std::function<void (const R &)>;

    AsyncRPCFunc(AsyncScheduler* sched, RPCSocketRef socket, uint32_t exprid) :
      sched(sched), socket(socket), exprid(exprid)
    {
      io<R>::prepare(&this->pr);
    }

    void operator()(const Args&... args, const K& k) {
      NetREPLSocket plain(-1);
      const auto& s = this->socket.get(plain);

      sendAsyncInvocation(s, this->exprid, args...);
      this->ks.push(k);
      this->sched->enqueue(this);
    }

    bool readAndFinish() override {
      if (this->ks.empty()) {
        // nothing here awaits a reply, so there is none to read: whoever
        // queued this reader has had its replies (a scheduler that left the
        // reader queued after a continuation threw gets here), and it is done
        this->sched->dequeue();
        return true;
      }

      NetREPLSocket plain(-1);
      const auto& s = this->socket.get(plain);
      bool complete;
      try {
        complete = io<R>::accum(s, &this->pr, &this->r);
      } catch (...) {
        failProtectedSocket(s);
        throw;
      }
      if (complete) {
        // This reply is complete: retire it, and be ready to read the next
        // one, _before_ its continuation runs. The continuation may throw, or
        // call the client's step() itself, and either way this reader must
        // not still be at the front of the queue with a read state that has
        // finished: handed back to accum, a finished state went on reading the
        // _next_ reply into the result it had already filled, past its end.
        K k = std::move(this->ks.front());
        this->ks.pop();
        this->pr = async_read_state();
        io<R>::prepare(&this->pr);
        this->sched->dequeue();

        R result = std::move(this->r);
        this->r = R();
        k(result);
        return true;
      } else {
        return false;
      }
    }
    void reset() override {
      this->ks = KS();
      this->r = R();
      this->pr = async_read_state();
      io<R>::prepare(&this->pr);
    }
  private:
    AsyncScheduler* sched;
    RPCSocketRef    socket;
    uint32_t        exprid;

    using async_read_state = typename io<R>::async_read_state;
    using KS = std::queue<K>;

    KS               ks;
    R                r;
    async_read_state pr;
  };
template <typename ... Args>
  struct AsyncRPCFunc<void(Args...)> {
    AsyncRPCFunc(AsyncScheduler*, RPCSocketRef socket, uint32_t exprid) : socket(socket), exprid(exprid) { }

    void operator()(const Args&... args) {
      NetREPLSocket plain(-1);
      const auto& s = this->socket.get(plain);

      sendAsyncInvocation(s, this->exprid, args...);
    }
  private:
    RPCSocketRef socket;
    uint32_t     exprid;
  };

#define PRIV_HNET_CLIENT_INIT_ASYNC_RPCFUNC(n, t, _) , n(this, &this->s, static_cast<uint32_t>(exprID_##n))
#define PRIV_HNET_CLIENT_MAKE_ASYNC_RPCFUNC(n, t, _) ::hobbes::net::AsyncRPCFunc<t> n;

#define DEFINE_ASYNC_NET_CLIENT(T, C...) \
  class T : public ::hobbes::net::AsyncScheduler { \
  private: \
    ::hobbes::net::NetREPLSocket s; \
  public: \
    T(int fd) : s(::hobbes::net::initClientSocket(fd, makeRPCDefs())) PRIV_HPPF_MAP(PRIV_HNET_CLIENT_INIT_ASYNC_RPCFUNC, C) { } \
    T(int fd, const ::hobbes::net::NetREPLClientAuthenticator& auth) : s(::hobbes::net::initClientSocket(fd, makeRPCDefs(), &auth)) PRIV_HPPF_MAP(PRIV_HNET_CLIENT_INIT_ASYNC_RPCFUNC, C) { } \
    T(const std::string& host, size_t port) : T(::hobbes::net::makeConnection(host, port)) { } \
    T(const std::string& host, size_t port, const ::hobbes::net::NetREPLClientAuthenticator& auth) : T(::hobbes::net::makeConnection(host, port), auth) { } \
    T(const std::string& host, const std::string& port) : T(::hobbes::net::makeConnection(host, port)) { } \
    T(const std::string& host, const std::string& port, const ::hobbes::net::NetREPLClientAuthenticator& auth) : T(::hobbes::net::makeConnection(host, port), auth) { } \
    T(const std::string& localAddr, const std::string& host, size_t port) : T(::hobbes::net::makeConnection(localAddr, host, port)) { } \
    T(const std::string& localAddr, const std::string& host, size_t port, const ::hobbes::net::NetREPLClientAuthenticator& auth) : T(::hobbes::net::makeConnection(localAddr, host, port), auth) { } \
    T(const std::string& localAddr, const std::string& host, const std::string& port) : T(::hobbes::net::makeConnection(localAddr, host, port)) { } \
    T(const std::string& localAddr, const std::string& host, const std::string& port, const ::hobbes::net::NetREPLClientAuthenticator& auth) : T(::hobbes::net::makeConnection(localAddr, host, port), auth) { } \
    T(const std::string& hostport) : T(::hobbes::net::makeConnection(hostport)) { } \
    T(const std::string& hostport, const ::hobbes::net::NetREPLClientAuthenticator& auth) : T(::hobbes::net::makeConnection(hostport), auth) { } \
    virtual ~T() { closeC(); } \
    int fd() const { return this->s.fd; } \
    void reconnect(int fd) { resetReaders(); closeC(); this->s = ::hobbes::net::initClientSocket(fd, makeRPCDefs()); } \
    void reconnect(int fd, const ::hobbes::net::NetREPLClientAuthenticator& auth) { resetReaders(); closeC(); this->s = ::hobbes::net::initClientSocket(fd, makeRPCDefs(), &auth); } \
    void reconnect(const std::string& host, size_t port) { reconnect(::hobbes::net::makeConnection(host, port)); } \
    void reconnect(const std::string& host, size_t port, const ::hobbes::net::NetREPLClientAuthenticator& auth) { reconnect(::hobbes::net::makeConnection(host, port), auth); } \
    void reconnect(const std::string& host, const std::string& port) { reconnect(::hobbes::net::makeConnection(host, port)); } \
    void reconnect(const std::string& host, const std::string& port, const ::hobbes::net::NetREPLClientAuthenticator& auth) { reconnect(::hobbes::net::makeConnection(host, port), auth); } \
    void reconnect(const std::string& localAddr, const std::string& host, size_t port) { reconnect(::hobbes::net::makeConnection(localAddr, host, port)); } \
    void reconnect(const std::string& localAddr, const std::string& host, size_t port, const ::hobbes::net::NetREPLClientAuthenticator& auth) { reconnect(::hobbes::net::makeConnection(localAddr, host, port), auth); } \
    void reconnect(const std::string& localAddr, const std::string& host, const std::string& port) { reconnect(::hobbes::net::makeConnection(localAddr, host, port)); } \
    void reconnect(const std::string& localAddr, const std::string& host, const std::string& port, const ::hobbes::net::NetREPLClientAuthenticator& auth) { reconnect(::hobbes::net::makeConnection(localAddr, host, port), auth); } \
    void reconnect(const std::string& hostport) { reconnect(::hobbes::net::makeConnection(hostport)); } \
    void reconnect(const std::string& hostport, const ::hobbes::net::NetREPLClientAuthenticator& auth) { reconnect(::hobbes::net::makeConnection(hostport), auth); } \
    void step() { while (!this->asyncReaders.empty()) { \
      if (this->asyncReaders.front()->readAndFinish()) { /* (it took itself off the queue: dequeue) */ } \
      else if (!this->s.records || !this->s.records->hasPlaintext()) break; \
    } } \
    size_t pendingRequests() const { return this->asyncReaders.size(); } \
    \
    PRIV_HPPF_MAP(PRIV_HNET_CLIENT_MAKE_ASYNC_RPCFUNC, C) \
  private: \
    enum ExprIDs { \
      NullExpr = 0 \
      PRIV_HPPF_MAP(PRIV_HNET_CLIENT_MAKE_EXPRID, C) \
    }; \
    static ::hobbes::net::RPCDefs makeRPCDefs() { \
      ::hobbes::net::RPCDefs result; \
      PRIV_HPPF_MAP(PRIV_HNET_CLIENT_MAKE_RPCDEF, C) \
      return result; \
    } \
    std::queue<::hobbes::net::AsyncReader*> asyncReaders; \
    void enqueue(::hobbes::net::AsyncReader* r) override { this->asyncReaders.push(r); } \
    void dequeue() override { if (!this->asyncReaders.empty()) this->asyncReaders.pop(); } \
    void resetReaders() { \
      while (!this->asyncReaders.empty()) { \
        this->asyncReaders.front()->reset(); \
        this->asyncReaders.pop(); \
      } \
    } \
    void closeC() { \
      if (this->s.fd != -1) ::close(this->s.fd); \
      this->s = ::hobbes::net::NetREPLSocket(-1); \
    } \
  };

}}

#endif

