
#include <hobbes/events/events.H>
#include <hobbes/events/httpd.H>
#include <hobbes/net.H>
#include <hobbes/util/str.H>

#include <atomic>
#include <memory>
#include <sstream>
#include <stdexcept>

#include <cctype>
#include <cerrno>
#include <cstring>
#include <arpa/inet.h>
#include <fcntl.h>
#include <netdb.h>
#include <netinet/in.h>
#include <sys/ioctl.h>
#include <sys/socket.h>
#include <sys/time.h>
#include <sys/types.h>
#include <unistd.h>

namespace hobbes {

static std::atomic<size_t> httpRequestBodyLimit{size_t(64) * 1024 * 1024};

size_t maxHTTPRequestBodyBytes() { return httpRequestBodyLimit.load(std::memory_order_relaxed); }
void setMaxHTTPRequestBodyBytes(size_t n) { httpRequestBodyLimit.store(n, std::memory_order_relaxed); }

namespace {

bool sameHTTPHeaderName(const std::string& x, const std::string& y) {
  if (x.size() != y.size()) {
    return false;
  }

  for (size_t i = 0; i < x.size(); ++i) {
    const auto xc = static_cast<unsigned char>(x[i]);
    const auto yc = static_cast<unsigned char>(y[i]);
    if (std::tolower(xc) != std::tolower(yc)) {
      return false;
    }
  }
  return true;
}

// HTTP header names are case-insensitive (RFC 9110 section 5.1), and proxies
// that bridge from HTTP/2 send them in lower case.
//
// A request read by this server holds each name once, whatever its case (see
// addHeader below). One built by hand can hold "X-Name" and "x-name" as two
// keys of the map; 'matches' then says how many there were, so that a caller
// who must not guess between them can refuse.
const std::string* findHTTPHeader(const HTTPRequest& req, const std::string& name, size_t* matches = nullptr) {
  const std::string* found = nullptr;
  size_t n = 0;
  for (const auto& header : req.headers) {
    if (sameHTTPHeaderName(header.first, name)) {
      if (found == nullptr) {
        found = &header.second;
      }
      ++n;
    }
  }
  if (matches != nullptr) {
    *matches = n;
  }
  return found;
}

} // namespace

bool httpHeaderMatches(const HTTPRequest& req, const std::string& name,
                       const std::string& expectedValue) {
  size_t matches = 0;
  const std::string* actualValue = findHTTPHeader(req, name, &matches);
  // two spellings of the name with a value each: there is no telling which
  // one the sender meant, so neither is taken as the secret
  if (actualValue == nullptr || matches != 1) {
    return false;
  }

  // volatile prevents the compiler from replacing this with an early-exit
  // string comparison. Iterate over the server-owned secret length so a
  // client cannot use matching-prefix timing to recover it byte by byte.
  volatile size_t difference = actualValue->size() ^ expectedValue.size();
  for (size_t i = 0; i < expectedValue.size(); ++i) {
    const auto actual = static_cast<unsigned char>(
        i < actualValue->size() ? (*actualValue)[i] : 0);
    const auto expected = static_cast<unsigned char>(expectedValue[i]);
    difference |= static_cast<size_t>(actual ^ expected);
  }
  return difference == 0;
}

bool httpSharedSecretAuthenticator(const HTTPRequest& req, void* ud) {
  const auto* shared = static_cast<const HTTPSharedSecret*>(ud);
  // An empty secret would match an empty header; never treat that as proof.
  return shared != nullptr && !shared->header.empty() &&
         !shared->secret.empty() &&
         httpHeaderMatches(req, shared->header, shared->secret);
}

namespace {

struct HTTPListener {
  HTTPRequestHandler       f;
  void*                    ud;
  HTTPRequestAuthenticator auth;
  void*                    authud;
};

// There is no WWW-Authenticate header, though RFC 9110 asks for one with a
// 401: the authenticator is the embedder's function, so the server cannot
// name the scheme it implements, and the built-in shared secret travels in a
// header of the embedder's choosing, which is none of the registered schemes.
// Naming "Basic" or "Bearer" would have a browser or client offer credentials
// that nothing here checks.
void writeUnauthorized(int s) {
  static const char response[] =
      "HTTP/1.1 401 Unauthorized\r\nContent-Type: text/plain\r\n"
      "Content-Length: 14\r\nConnection: close\r\n\r\nUnauthorized.\n";
  // Best effort on a non-blocking socket: the connection is closed next
  // either way, and the handler is never reached.
  ssize_t ignored = ::send(s, response, sizeof(response) - 1, MSG_NOSIGNAL);
  (void)ignored;

  // The request is refused as soon as its headers are read, so a body may be
  // on its way. Closing a socket with unread input resets the connection, and
  // the client may then never see the answer above. Throw away what has
  // already arrived (a bounded amount, without waiting for more); a client
  // still sending after that gets the reset.
  ::shutdown(s, SHUT_WR);
  char discard[4096];
  for (size_t total = 0; total < 16 * sizeof(discard);) {
    const ssize_t n = ::read(s, discard, sizeof(discard));
    if (n <= 0) {
      break;
    }
    total += static_cast<size_t>(n);
  }
}

// an IPv4 address in 127.0.0.0/8
bool isLoopbackIPv4(const sockaddr* a) {
  return a != nullptr && a->sa_family == AF_INET &&
         (ntohl(reinterpret_cast<const sockaddr_in*>(a)->sin_addr.s_addr) >> 24) == 127;
}

std::string showIPv4(const sockaddr* a) {
  char b[INET_ADDRSTRLEN] = "?";
  if (a != nullptr && a->sa_family == AF_INET) {
    inet_ntop(AF_INET, &reinterpret_cast<const sockaddr_in*>(a)->sin_addr, b, sizeof(b));
  }
  return b;
}

std::string unauthenticatedListenerRefusal(const std::string& address, const std::string& host) {
  return "installHTTPD: refusing an unauthenticated listener on "
         "non-loopback address " + address + " (host '" + host +
         "'); supply an HTTPRequestAuthenticator";
}

// Create a listening socket for the HTTP server, on IPv4 as allocateServer
// (hobbes/ipc/net.H) does.
//
// With 'loopbackOnly' (a listener without an authenticator, STRFR-433922)
// only an address in 127.0.0.0/8 is ever bound: a candidate address outside
// it is skipped without a socket being made for it, so a name with several
// addresses is served on its loopback one, and the address the socket did
// bind is read back and checked before listen(), so a refused address never
// accepts a connection. The unauthenticated net REPL listeners are held to
// the same rule in the same way (lib/hobbes/ipc/net.C); the two can share one
// function once both are in.
int allocateHTTPServer(int port, const std::string& host, bool loopbackOnly) {
  struct addrinfo* addrs = net::lookupAddrInfo(host, std::to_string(port));
  struct addrinfo* p = nullptr;
  int s = -1;
  int bindErrno = 0;
  bool triedToBind = false;
  std::string refused;
  for (p = addrs; p != nullptr; p = p->ai_next) {
    if (p->ai_family != AF_INET || p->ai_protocol != IPPROTO_TCP) {
      continue;
    }
    if (loopbackOnly && !isLoopbackIPv4(p->ai_addr)) {
      if (refused.empty()) {
        refused = showIPv4(p->ai_addr);
      }
      continue;
    }
    s = socket(p->ai_family, p->ai_socktype, p->ai_protocol);
    if (s == -1) {
      const std::string err = strerror(errno);
      freeaddrinfo(addrs);
      throw std::runtime_error("Unable to allocate socket: " + err);
    }
    // make sure that we can quickly restart the server if necessary
    int ra = 1;
    setsockopt(s, SOL_SOCKET, SO_REUSEADDR, reinterpret_cast<char*>(&ra), sizeof(ra));
    triedToBind = true;
    if (bind(s, p->ai_addr, p->ai_addrlen) == 0) {
      break;
    }
    bindErrno = errno;
    close(s);
  }
  freeaddrinfo(addrs);
  if (p == nullptr) {
    // Every usable address was refused: say so. If a loopback address was
    // there too and could not be bound, that is a bind error, as it would be
    // for an authenticated listener.
    if (!refused.empty() && !triedToBind) {
      throw std::runtime_error(unauthenticatedListenerRefusal(refused, host));
    }
    throw std::runtime_error(
        "Unable to bind socket to address: " +
        (triedToBind ? std::string(strerror(bindErrno))
                     : "no IPv4 address for host '" + host + "'"));
  }
  if (loopbackOnly) {
    sockaddr_in bound;
    memset(&bound, 0, sizeof(bound));
    socklen_t boundSize = sizeof(bound);
    auto* b = reinterpret_cast<sockaddr*>(&bound);
    if (getsockname(s, b, &boundSize) != 0 || !isLoopbackIPv4(b)) {
      const std::string address = showIPv4(b);
      close(s);
      throw std::runtime_error(unauthenticatedListenerRefusal(address, host));
    }
  }
  // and then start to listen
  if (listen(s, SOMAXCONN) == -1) {
    const std::string err = strerror(errno);
    close(s);
    throw std::runtime_error("Unable to listen on address: " + err);
  }
  return s;
}

} // namespace

// evaluate HTTP request data until completed
class PartialHTTPRequestState {
public:
  PartialHTTPRequestState(int s, const HTTPListener* l) : s(s), l(l), state(Method), len(0), requestLineBytes(0), headerBytes(0), headerCount(0), rejected(false), authorized(false) {
  }

  bool transition(const char* b, const char* e) {
    while (b != e) {
      if (!transition(*b)) {
        // A completed request is dispatched; a rejected request is dropped
        // without handing a partial request to the application handler.
        if (!this->rejected) {
          dispatch();
        }
        return false;
      }
      ++b;
    }
    return true;
  }
private:
  int                 s;
  const HTTPListener* l;

  // Every request that gets here went through endHeaders, where the
  // authenticator ran, so no handler can forget to check it. 'authorized'
  // holds that to account should the parser ever grow another way here.
  void dispatch() {
    if (this->l->auth != nullptr && !this->authorized) {
      return;
    }
    this->l->f(this->req, this->s, this->l->ud);
  }

  // The authenticator runs once, when the headers are complete and before
  // any of the body is read or buffered: it sees the method, the document and
  // the headers, and an empty 'data'. A client it turns away is answered 401
  // having made the server hold no more than the request line and headers
  // (maxRequestLineBytes + maxHeaderBytes), never the body it declares.
  bool authenticate() {
    if (this->l->auth == nullptr) {
      return true;
    }
    if (!this->l->auth(this->req, this->l->authud)) {
      writeUnauthorized(this->s);
      return false;
    }
    this->authorized = true;
    return true;
  }

  // RFC 9110 section 5.3: a field name sent more than once, in any mix of
  // case, is one field whose value is the values in order, joined by ", ".
  // So the map holds each name once (under its first spelling), and neither
  // the authenticator nor the handler can be shown a different one of two
  // values than the other saw. A repeated secret header therefore never
  // equals the secret, and a repeated Content-Length is not a number.
  void addHeader(const std::string& name, const std::string& value) {
    for (auto& header : this->req.headers) {
      if (sameHTTPHeaderName(header.first, name)) {
        header.second += ", " + value;
        return;
      }
    }
    this->req.headers[name] = value;
  }

  enum State {
    Method = 0,
    Document,
    FindHeaderBegin,
    HeaderNameOrEnd,
    HeadersEndLF,
    HeaderName,
    HeaderValue,
    AccData
  };
  State state;

  std::ostringstream r0;
  std::ostringstream r1;
  size_t             len;
  size_t             requestLineBytes;
  size_t             headerBytes;
  size_t             headerCount;
  bool               rejected;
  bool               authorized;

  HTTPRequest req;

  static constexpr size_t maxRequestLineBytes = 8192;
  static constexpr size_t maxHeaderBytes = 65536;
  static constexpr size_t maxHeaderCount = 100;

  // the headers are complete: authenticate, then dispatch now or read the
  // body they declare
  bool endHeaders() {
    if (!authenticate()) {
      this->rejected = true;
      return false;
    }
    const std::string* cl = findHTTPHeader(this->req, "Content-Length");
    if (cl == nullptr) {
      return false;
    }
    // ">> size_t" turns a "-1" into SIZE_MAX and then AccData buffers
    // forever; parse strictly and hold it to a bound. A malformed or
    // over-limit value is refused; a well-formed 0 is a complete
    // request with no body and dispatches as it did before.
    if (!str::parseNonNegative(*cl, maxHTTPRequestBodyBytes(), &this->len)) {
      this->rejected = true;
      return false;
    }
    if (this->len == 0) {
      return false;
    }
    this->state = AccData;
    return true;
  }

  bool transition(char c) {
    if (this->state == Method || this->state == Document || this->state == FindHeaderBegin) {
      if (++this->requestLineBytes > maxRequestLineBytes) {
        this->rejected = true;
        return false;
      }
    } else if (this->state == HeaderNameOrEnd || this->state == HeaderName || this->state == HeaderValue) {
      if (++this->headerBytes > maxHeaderBytes) {
        this->rejected = true;
        return false;
      }
    }

    switch (this->state) {
    case Method:
      if (c != ' ') {
        this->r0.put(c);
      } else {
        this->req.method = this->r0.str();
        this->r0.str("");

        this->state = Document;
        break;
      }
      break;
    case Document:
      if (c != ' ') {
        this->r0.put(c);
      } else {
        this->req.document = this->r0.str();
        this->r0.str("");

        this->state = FindHeaderBegin;
      }
      break;
    case FindHeaderBegin:
      if (c == '\n') {
        this->state = HeaderNameOrEnd;
      }
      break;
    case HeaderNameOrEnd:
      if (c == '\r') {
        // the blank line that ends the headers is "\r\n"; its '\n' is not
        // the first byte of the body
        this->state = HeadersEndLF;
      } else if (c == '\n') {
        return endHeaders();
      } else {
        this->r0.put(c);
        this->state = HeaderName;
      }
      break;
    case HeaderName:
      if (c == ':') {
        this->state = HeaderValue;
      } else {
        this->r0.put(c);
      }
      break;
    case HeaderValue:
      if (c == '\n') {
        if (++this->headerCount > maxHeaderCount) {
          this->rejected = true;
          return false;
        }
        addHeader(this->r0.str(), str::trim(this->r1.str()));

        this->r0.str("");
        this->r1.str("");

        this->state = HeaderNameOrEnd;
      } else {
        this->r1.put(c);
      }
      break;
    case HeadersEndLF:
      if (c != '\n') {
        this->rejected = true;
        return false;
      }
      return endHeaders();
    case AccData:
      this->req.data.push_back(c);
      if (this->req.data.size() >= this->len) {
        return false;
      }
      break;
    }
    return true;
  }
};

void evaluatePartialHTTPRequest(int c, void* ud) {
  auto* s = reinterpret_cast<PartialHTTPRequestState*>(ud);

  char buf[1024];
  ssize_t m = 0;
  bool terminal = false;
  do {
    m = read(c, buf, sizeof(buf));
    terminal = (m == 0 || (m == -1 && errno != EAGAIN) || (m > 0 && !s->transition(buf, buf + m)));
  } while (m > 0 && !terminal);

  if (terminal) {
    unregisterEventHandler(c);
    close(c);
    delete s;
  }
}

// A ceiling on how long one blocking send of a reply can hold the shared event
// loop. A request is read without blocking, but a handler is free to put its
// connection back in blocking mode to write the reply (hi -w does), and a
// client that sends a request and then never reads would otherwise park the
// loop in that write for as long as it stays connected, once its receive
// window and the local send buffer are full. With SO_SNDTIMEO such a send
// fails with EAGAIN instead (or returns the short count of what did go),
// which a handler has to take as the end of the reply and not try again.
//
// This is the bound that net REPL connections have for their blocking sends
// (netREPLSendTimeoutSeconds in lib/hobbes/ipc/net.C), with the same limits:
// it applies to each send, not to a whole reply, so it stops a client that
// has stopped reading and not one that reads slowly. It has no effect on a
// connection that is left non-blocking.
static const time_t httpSendTimeoutSeconds = 10;

int installHTTPD(int port, HTTPRequestHandler f, void* ud) {
  // HTTP handlers can evaluate native code in this process. Keep the
  // convenient port-only API local to this host. The host overload without
  // an authenticator is held to loopback too; callers that deliberately
  // listen on another address must use the overload that takes an
  // HTTPRequestAuthenticator.
  return installHTTPD("127.0.0.1", port, f, ud);
}

namespace {

int listenHTTPD(const std::string& host, int port, const HTTPListener& l) {
  // HTTP handlers can evaluate native code in this process, so a listener
  // without an authenticator is only ever bound to loopback, and is refused
  // (before it listens) when the host has no loopback address.
  int s = allocateHTTPServer(port, host, l.auth == nullptr);

  const HTTPListener* listener = new HTTPListener(l);

  // An accept() that fails for want of something (descriptors, say) leaves
  // the connection waiting and the socket readable, and the event loop would
  // call this handler again at once, for as long as that lasted. The socket
  // is left for 100ms after such a failure instead (see AcceptPause), which is
  // said once on standard error for as long as the error stays the same.
  const auto pause = std::make_shared<AcceptPause>(s, reportAcceptPauseToStderr("the HTTP listener on descriptor " + str::from(s)));

  registerEventHandler(
    s,
    [listener, pause](int s) {
      int c = acceptConnection(s);
      if (c == -1) {
        pause->failed(errno);
      } else {
        pause->accepted();

        // best effort: if this cannot be set the connection still works, and
        // a handler's blocking sends are unbounded as they were
        struct timeval sndTimeout;
        sndTimeout.tv_sec  = httpSendTimeoutSeconds;
        sndTimeout.tv_usec = 0;
        setsockopt(c, SOL_SOCKET, SO_SNDTIMEO, &sndTimeout, sizeof(sndTimeout));

        fcntl(c, F_SETFL, fcntl(c, F_GETFL) | O_NONBLOCK);
        registerEventHandler(c, &evaluatePartialHTTPRequest, reinterpret_cast<void*>(new PartialHTTPRequestState(c, listener)));
      }
    }
  );

  return s;
}

} // namespace

int installHTTPD(const std::string& host, int port, HTTPRequestHandler f,
                 void* ud) {
  return listenHTTPD(host, port, HTTPListener{f, ud, nullptr, nullptr});
}

int installHTTPD(const std::string& host, int port, HTTPRequestHandler f,
                 void* ud, HTTPRequestAuthenticator auth, void* authud) {
  if (auth == nullptr) {
    throw std::runtime_error(
        "installHTTPD: the authenticated overload needs an authenticator");
  }
  return listenHTTPD(host, port, HTTPListener{f, ud, auth, authud});
}

}

