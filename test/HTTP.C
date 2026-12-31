#include "test.H"

#include <hobbes/events/events.H>
#include <hobbes/events/httpd.H>
#include <hobbes/hobbes.H>
#include "../bin/hi/www.H"

#include <cerrno>
#include <csignal>
#include <algorithm>
#include <atomic>
#include <chrono>
#include <climits>
#include <cstdint>
#include <cstring>
#include <future>
#include <iostream>
#include <memory>
#include <mutex>
#include <stdexcept>
#include <string>
#include <thread>
#include <utility>
#include <vector>

#include <cstdlib>
#include <cstdio>
#include <fstream>
#include <functional>
#include <sstream>

#include <fcntl.h>
#include <ftw.h>
#include <sys/stat.h>

#include <netinet/in.h>
#include <poll.h>
#include <sys/socket.h>
#include <sys/time.h>
#include <unistd.h>

using namespace hobbes;

namespace {

void ignoreRequest(const HTTPRequest &, int, void *) {}
void countRequest(const HTTPRequest &, int, void *ud) {
  ++*static_cast<int*>(ud);
}
void recordRequestBody(const HTTPRequest &req, int, void *ud) {
  static_cast<std::vector<std::string>*>(ud)->emplace_back(req.data.begin(), req.data.end());
}

class RegisteredHTTPListener {
public:
  explicit RegisteredHTTPListener(int fd) : fd(fd) {}
  ~RegisteredHTTPListener() {
    unregisterEventHandler(fd);
    close(fd);
  }

  int get() const { return fd; }

private:
  int fd;
};

// how many descriptors this process has open (among the first 1024):
// unchanged across code that closes everything it opens
int openDescriptors() {
  int n = 0;
  for (int fd = 0; fd < 1024; ++fd) {
    if (fcntl(fd, F_GETFD) != -1) {
      ++n;
    }
  }
  return n;
}

uint32_t boundIPv4Address(int fd) {
  sockaddr_in address = {};
  socklen_t addressSize = sizeof(address);
  if (getsockname(fd, reinterpret_cast<sockaddr *>(&address), &addressSize) !=
      0) {
    throw std::runtime_error("Unable to inspect HTTP listening address");
  }
  if (address.sin_family != AF_INET) {
    throw std::runtime_error("HTTP listener did not use IPv4");
  }
  return ntohl(address.sin_addr.s_addr);
}

uint16_t boundIPv4Port(int fd) {
  sockaddr_in address = {};
  socklen_t addressSize = sizeof(address);
  if (getsockname(fd, reinterpret_cast<sockaddr *>(&address), &addressSize) != 0) {
    throw std::runtime_error("Unable to inspect HTTP listening port");
  }
  return ntohs(address.sin_port);
}

int connectHTTPClient(int listener) {
  int client = socket(AF_INET, SOCK_STREAM, 0);
  if (client < 0) {
    throw std::runtime_error("Unable to allocate HTTP client socket");
  }

  sockaddr_in address = {};
  address.sin_family = AF_INET;
  address.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
  address.sin_port = htons(boundIPv4Port(listener));
  if (connect(client, reinterpret_cast<sockaddr*>(&address), sizeof(address)) != 0) {
    close(client);
    throw std::runtime_error("Unable to connect HTTP client socket");
  }
  return client;
}

// Run the event loop for one batch of events, or for about a second if there
// are none. (Without a stop function stepEventLoop waits for an event however
// long that takes on kqueue, whatever timeout it is given.)
void stepEventLoopBriefly() {
  const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(1);
  stepEventLoop(100, [deadline]() { return std::chrono::steady_clock::now() >= deadline; });
}

void recordRequestHeaders(const HTTPRequest &req, int, void *ud) {
  static_cast<std::vector<HTTPRequest::Headers>*>(ud)->push_back(req.headers);
}

// What the server sent back, waiting no longer than the time given: "" if
// that was nothing (it closed the connection, or has not answered).
std::string receiveWithin(int client, int milliseconds) {
  pollfd p = {};
  p.fd = client;
  p.events = POLLIN;
  if (poll(&p, 1, milliseconds) <= 0) {
    return "";
  }
  char response[512];
  const ssize_t n = recv(client, response, sizeof(response), 0);
  return n > 0 ? std::string(response, static_cast<size_t>(n)) : std::string();
}

// Send a whole request and run the event loop until the server has answered
// or closed the connection, for a few seconds at most.
std::string answerTo(int listener, const std::string& request) {
  int client = connectHTTPClient(listener);
  if (send(client, request.data(), request.size(), 0) != static_cast<ssize_t>(request.size())) {
    close(client);
    throw std::runtime_error("Unable to send an HTTP request");
  }
  // the answer takes a moment to cross loopback after the step that sent it:
  // wait that moment for it before stepping again, since a step with nothing
  // to do lasts its whole second
  pollfd p = {};
  p.fd = client;
  p.events = POLLIN;
  for (int i = 0; i < 6; ++i) {
    stepEventLoopBriefly();
    if (poll(&p, 1, 10) > 0) {
      break;
    }
  }
  const std::string response = receiveWithin(client, 0);
  close(client);
  return response;
}

bool isUnauthorized(const std::string& response) {
  return response.compare(0, 25, "HTTP/1.1 401 Unauthorized") == 0;
}

// an authenticator that notes what it was shown and answers as it is told to
struct AuthenticatorLog {
  bool        allow = false;
  int         calls = 0;
  size_t      bodyBytesSeen = 0;
  std::string method;
  std::string document;
  std::string contentLength;
};
bool loggingAuthenticator(const HTTPRequest &req, void *ud) {
  auto* log = static_cast<AuthenticatorLog*>(ud);
  ++log->calls;
  log->bodyBytesSeen += req.data.size();
  log->method = req.method;
  log->document = req.document;
  auto cl = req.headers.find("Content-Length");
  log->contentLength = cl == req.headers.end() ? "" : cl->second;
  return log->allow;
}

} // namespace

TEST(HTTP, bindsToLoopbackByDefault) {
  RegisteredHTTPListener defaultListener(installHTTPD(0, &ignoreRequest));
  EXPECT_EQ(boundIPv4Address(defaultListener.get()),
            static_cast<uint32_t>(INADDR_LOOPBACK));

  RegisteredHTTPListener explicitLoopback(
      installHTTPD("127.0.0.1", 0, &ignoreRequest));
  EXPECT_EQ(boundIPv4Address(explicitLoopback.get()),
            static_cast<uint32_t>(INADDR_LOOPBACK));
}

// STRFR-433922: without an authenticator nothing but loopback can be bound,
// whatever the host string says.
TEST(HTTP, RefusesAnUnauthenticatedNonLoopbackListener) {
  // the refusal names the address that would have been bound
  EXPECT_EXCEPTION_MSG(installHTTPD("0.0.0.0", 0, &ignoreRequest),
                       std::runtime_error,
                       "installHTTPD: refusing an unauthenticated listener on "
                       "non-loopback address 0.0.0.0 (host '0.0.0.0'); supply "
                       "an HTTPRequestAuthenticator");
  // no host is every interface
  EXPECT_EXCEPTION_MSG(installHTTPD("", 0, &ignoreRequest),
                       std::runtime_error,
                       "non-loopback address 0.0.0.0 (host '')");
  EXPECT_EXCEPTION(installHTTPD("0.0.0.0", 0, &ignoreRequest, nullptr,
                                nullptr, nullptr));
}

// Nothing is left listening by a refusal: the address is refused before a
// socket is made for it. (That it is refused before listen(), and not after
// as it once was, is not something a test can see from outside.)
TEST(HTTP, ARefusedListenerLeavesNoSocketBehind) {
  const int openBefore = openDescriptors();
  for (int i = 0; i < 3; ++i) {
    EXPECT_EXCEPTION(installHTTPD("0.0.0.0", 0, &ignoreRequest));
  }
  EXPECT_EQ(openDescriptors(), openBefore);
}

// A name is bound on the loopback address it has (other addresses are passed
// over, not refused), and any address in 127.0.0.0/8 is loopback.
TEST(HTTP, UnauthenticatedListenerBindsTheLoopbackAddressOfAName) {
  RegisteredHTTPListener named(installHTTPD("localhost", 0, &ignoreRequest));
  EXPECT_EQ(boundIPv4Address(named.get()) >> 24, static_cast<uint32_t>(127));

  RegisteredHTTPListener first(installHTTPD("127.0.0.1", 0, &ignoreRequest));
  EXPECT_EQ(boundIPv4Address(first.get()), static_cast<uint32_t>(INADDR_LOOPBACK));
}

TEST(HTTP, AuthenticatedListenerMayBindAnyInterface) {
  HTTPSharedSecret secret{"X-Hobbes-Proxy-Secret", "s3cret"};
  RegisteredHTTPListener listener(
      installHTTPD("0.0.0.0", 0, &ignoreRequest, nullptr,
                   &httpSharedSecretAuthenticator, &secret));
  EXPECT_EQ(boundIPv4Address(listener.get()),
            static_cast<uint32_t>(INADDR_ANY));
}

TEST(HTTP, SharedSecretAuthenticatorNeverAcceptsAnEmptySecret) {
  HTTPRequest request;
  request.headers["X-Hobbes-Proxy-Secret"] = "";
  HTTPSharedSecret empty{"X-Hobbes-Proxy-Secret", ""};
  EXPECT_TRUE(!httpSharedSecretAuthenticator(request, &empty));
  EXPECT_TRUE(!httpSharedSecretAuthenticator(request, nullptr));

  request.headers["X-Hobbes-Proxy-Secret"] = "s3cret";
  HTTPSharedSecret secret{"X-Hobbes-Proxy-Secret", "s3cret"};
  EXPECT_TRUE(httpSharedSecretAuthenticator(request, &secret));
}

// The authenticator runs before the handler: a request without the secret is
// answered 401 and never dispatched; one with it reaches the handler.
TEST(HTTP, AuthenticatorGatesEveryRequestBeforeDispatch) {
  int requests = 0;
  HTTPSharedSecret secret{"X-Hobbes-Proxy-Secret", "s3cret"};
  RegisteredHTTPListener listener(
      installHTTPD("127.0.0.1", 0, &countRequest, &requests,
                   &httpSharedSecretAuthenticator, &secret));

  for (const std::string& headers : {
           std::string(""),
           std::string("X-Hobbes-Proxy-Secret: wrong\r\n"),
           std::string("X-Hobbes-Proxy-Secret: s3cre\r\n")}) {
    int client = connectHTTPClient(listener.get());
    const std::string request = "GET /static.txt HTTP/1.1\r\n" + headers + "\r\n";
    EXPECT_EQ(send(client, request.data(), request.size(), 0),
              static_cast<ssize_t>(request.size()));
    EXPECT_TRUE(stepEventLoop(1000)); // accept
    EXPECT_TRUE(stepEventLoop(1000)); // authenticate the completed request
    char response[64] = {};
    const ssize_t n = recv(client, response, sizeof(response) - 1, 0);
    EXPECT_TRUE(n > 0);
    EXPECT_EQ(std::string(response).substr(0, 25),
              std::string("HTTP/1.1 401 Unauthorized"));
    close(client);
  }
  EXPECT_EQ(requests, 0);

  int client = connectHTTPClient(listener.get());
  const std::string request =
      "GET / HTTP/1.1\r\nx-hobbes-proxy-secret: s3cret\r\n\r\n";
  EXPECT_EQ(send(client, request.data(), request.size(), 0),
            static_cast<ssize_t>(request.size()));
  EXPECT_TRUE(stepEventLoop(1000)); // accept
  EXPECT_TRUE(stepEventLoop(1000)); // dispatch the authenticated request
  EXPECT_EQ(requests, 1);
  close(client);
}

// The authenticator runs when the headers are complete, before any of the
// body is read: a client that is turned away has not made the server wait
// for, or hold, the megabyte it says is coming.
TEST(HTTP, AuthenticatesBeforeReadingTheBody) {
  std::vector<std::string> bodies;
  AuthenticatorLog log;
  RegisteredHTTPListener listener(
      installHTTPD("127.0.0.1", 0, &recordRequestBody, &bodies,
                   &loggingAuthenticator, &log));

  {
    int client = connectHTTPClient(listener.get());
    const std::string headers =
        "POST /upload HTTP/1.1\r\nContent-Length: 1048576\r\n\r\n";
    EXPECT_EQ(send(client, headers.data(), headers.size(), 0),
              static_cast<ssize_t>(headers.size()));
    for (int i = 0; i < 6 && log.calls == 0; ++i) {
      stepEventLoopBriefly();
    }
    EXPECT_EQ(log.calls, 1);
    EXPECT_EQ(log.method, std::string("POST"));
    EXPECT_EQ(log.document, std::string("/upload"));
    EXPECT_EQ(log.contentLength, std::string("1048576"));
    EXPECT_EQ(log.bodyBytesSeen, static_cast<size_t>(0));
    // answered, with not a byte of the body sent
    EXPECT_TRUE(isUnauthorized(receiveWithin(client, 2000)));
    // and the connection is closed, not held open for the body
    EXPECT_EQ(receiveWithin(client, 2000), std::string());
    EXPECT_TRUE(bodies.empty());
    close(client);
  }

  // a request that is let through is authenticated once, on its headers, and
  // its body then reaches the handler whole
  log = AuthenticatorLog();
  log.allow = true;
  {
    int client = connectHTTPClient(listener.get());
    const std::string headers =
        "POST /upload HTTP/1.1\r\nContent-Length: 5\r\n\r\n";
    EXPECT_EQ(send(client, headers.data(), headers.size(), 0),
              static_cast<ssize_t>(headers.size()));
    for (int i = 0; i < 6 && log.calls == 0; ++i) {
      stepEventLoopBriefly();
    }
    EXPECT_EQ(log.calls, 1);
    EXPECT_TRUE(bodies.empty());

    EXPECT_EQ(send(client, "hello", 5, 0), static_cast<ssize_t>(5));
    for (int i = 0; i < 6 && bodies.empty(); ++i) {
      stepEventLoopBriefly();
    }
    EXPECT_EQ(log.calls, 1);
    EXPECT_EQ(log.bodyBytesSeen, static_cast<size_t>(0));
    EXPECT_EQ(bodies.size(), static_cast<size_t>(1));
    if (!bodies.empty()) {
      EXPECT_EQ(bodies[0], std::string("hello"));
    }
    close(client);
  }
}

// A refused request that did send its body (in the same write as its
// headers, as clients do) still gets its answer.
TEST(HTTP, AnswersARefusedRequestThatCameWithItsBody) {
  int requests = 0;
  HTTPSharedSecret secret{"X-Hobbes-Proxy-Secret", "s3cret"};
  RegisteredHTTPListener listener(
      installHTTPD("127.0.0.1", 0, &countRequest, &requests,
                   &httpSharedSecretAuthenticator, &secret));

  const std::string body(3000, 'x');
  EXPECT_TRUE(isUnauthorized(answerTo(
      listener.get(), "POST / HTTP/1.1\r\nContent-Length: 3000\r\n\r\n" + body)));
  EXPECT_EQ(requests, 0);
}

// A header name sent more than once is one header to the authenticator and
// to the handler alike, so there is no choosing which value each one sees.
TEST(HTTP, JoinsRepeatedHeadersWhateverTheirCase) {
  std::vector<HTTPRequest::Headers> seen;
  RegisteredHTTPListener listener(installHTTPD(0, &recordRequestHeaders, &seen));

  answerTo(listener.get(),
           "GET / HTTP/1.1\r\nX-Tag: a\r\nOther: 1\r\nx-tag:  b \r\nX-TAG: c\r\n\r\n");
  EXPECT_EQ(seen.size(), static_cast<size_t>(1));
  if (!seen.empty()) {
    EXPECT_EQ(seen[0].size(), static_cast<size_t>(2));
    EXPECT_EQ(seen[0]["X-Tag"], std::string("a, b, c"));
    EXPECT_EQ(seen[0]["Other"], std::string("1"));
  }
}

// ... which means a repeated secret header is never the secret, whichever of
// its values is the right one and however each is spelled.
TEST(HTTP, RefusesARequestThatRepeatsTheSecretHeader) {
  int requests = 0;
  HTTPSharedSecret secret{"X-Hobbes-Proxy-Secret", "s3cret"};
  RegisteredHTTPListener listener(
      installHTTPD("127.0.0.1", 0, &countRequest, &requests,
                   &httpSharedSecretAuthenticator, &secret));

  for (const std::string& headers : {
           std::string("X-Hobbes-Proxy-Secret: wrong\r\nX-Hobbes-Proxy-Secret: s3cret\r\n"),
           std::string("X-Hobbes-Proxy-Secret: s3cret\r\nX-Hobbes-Proxy-Secret: wrong\r\n"),
           std::string("x-hobbes-proxy-secret: wrong\r\nX-Hobbes-Proxy-Secret: s3cret\r\n"),
           std::string("X-Hobbes-Proxy-Secret: s3cret\r\nx-hobbes-proxy-secret: wrong\r\n"),
           std::string("X-HOBBES-PROXY-SECRET: s3cret\r\nx-hobbes-proxy-secret: s3cret\r\n"),
           std::string("X-Hobbes-Proxy-Secret: s3cret\r\nX-Hobbes-Proxy-Secret:\r\n")}) {
    EXPECT_TRUE(isUnauthorized(
        answerTo(listener.get(), "GET / HTTP/1.1\r\n" + headers + "\r\n")));
  }
  EXPECT_EQ(requests, 0);

  // whitespace around the one value sent is not part of it
  EXPECT_EQ(answerTo(listener.get(),
                     "GET / HTTP/1.1\r\nX-Hobbes-Proxy-Secret: \t s3cret \t\r\n\r\n"),
            std::string());
  EXPECT_EQ(requests, 1);
}

// Two lengths are no length: the body is not read by whichever one the map
// happens to give first.
TEST(HTTP, RejectsARepeatedContentLengthWithoutDispatch) {
  int requests = 0;
  RegisteredHTTPListener listener(installHTTPD(0, &countRequest, &requests));

  for (const std::string& headers : {
           std::string("Content-Length: 5\r\nContent-Length: 5\r\n"),
           std::string("Content-Length: 5\r\ncontent-length: 1\r\n"),
           std::string("content-length: 0\r\nContent-Length: 5\r\n")}) {
    answerTo(listener.get(), "POST / HTTP/1.1\r\n" + headers + "\r\nhello");
  }
  EXPECT_EQ(requests, 0);
}

// The comparison is of every byte: a secret with whitespace at an end is a
// different secret. (Off the wire a header value never has any, so such a
// secret matches nothing; httpd.H says to strip it when loading it.)
TEST(HTTP, ComparesTheSecretExactlyAndRefusesAnAmbiguousHeader) {
  HTTPRequest request;
  request.headers["X-Hobbes-Proxy-Secret"] = "s3cret";
  EXPECT_TRUE(httpHeaderMatches(request, "x-hobbes-proxy-secret", "s3cret"));
  EXPECT_TRUE(!httpHeaderMatches(request, "X-Hobbes-Proxy-Secret", "s3cret "));
  EXPECT_TRUE(!httpHeaderMatches(request, "X-Hobbes-Proxy-Secret", " s3cret"));
  EXPECT_TRUE(!httpHeaderMatches(request, "X-Hobbes-Proxy-Secret", "s3cret\n"));
  EXPECT_TRUE(!httpHeaderMatches(request, "X-Hobbes-Proxy-Secret", ""));
  request.headers["X-Hobbes-Proxy-Secret"] = "s3cret ";
  EXPECT_TRUE(!httpHeaderMatches(request, "X-Hobbes-Proxy-Secret", "s3cret"));

  // a request built by hand can hold the name under two spellings; whichever
  // of them is right, the pair is not taken for the secret
  HTTPSharedSecret secret{"X-Hobbes-Proxy-Secret", "s3cret"};
  for (const auto& values : {std::make_pair("s3cret", "wrong"),
                             std::make_pair("wrong", "s3cret"),
                             std::make_pair("s3cret", "s3cret")}) {
    HTTPRequest twice;
    twice.headers["X-Hobbes-Proxy-Secret"] = values.first;
    twice.headers["x-hobbes-proxy-secret"] = values.second;
    EXPECT_TRUE(!httpHeaderMatches(twice, "X-Hobbes-Proxy-Secret", "s3cret"));
    EXPECT_TRUE(!httpSharedSecretAuthenticator(twice, &secret));
  }
}

TEST(HTTP, matchesSecretHeadersCaseInsensitively) {
  HTTPRequest request;
  request.headers["x-hObBeS-pRoXy-SeCrEt"] = "correct horse battery staple";

  EXPECT_TRUE(httpHeaderMatches(request, "X-Hobbes-Proxy-Secret",
                                "correct horse battery staple"));
  EXPECT_TRUE(!httpHeaderMatches(request, "X-Hobbes-Proxy-Secret",
                                 "correct horse battery staplf"));
  EXPECT_TRUE(!httpHeaderMatches(request, "X-Hobbes-Proxy-Secret",
                                 "correct horse battery"));
  EXPECT_TRUE(!httpHeaderMatches(request, "X-Hobbes-Proxy-Secret",
                                 "correct horse battery staple!"));
  EXPECT_TRUE(!httpHeaderMatches(request, "Authorization",
                                 "correct horse battery staple"));
}

TEST(HTTP, identifiesEveryExecutableWebRoute) {
  HTTPRequest request;

  request.document = "/";
  EXPECT_TRUE(!hi::isWebEvalRequest(request));
  request.document = "/index.html?theme=light";
  EXPECT_TRUE(!hi::isWebEvalRequest(request));
  request.document = "/?1%2B1";
  EXPECT_TRUE(hi::isWebEvalRequest(request));
  request.document = "/report.hxp";
  EXPECT_TRUE(hi::isWebEvalRequest(request));
  request.document = "/report.hxp?desk=FX";
  EXPECT_TRUE(hi::isWebEvalRequest(request));
  request.document = "/report.hxp/";
  EXPECT_TRUE(hi::isWebEvalRequest(request));
  request.document = "/reports//./daily.hxp//?desk=FX";
  EXPECT_TRUE(hi::isWebEvalRequest(request));
  request.document = "/reports/archive/../daily.hxp/.";
  EXPECT_TRUE(hi::isWebEvalRequest(request));
  request.document = "/report.hxp.txt";
  EXPECT_TRUE(!hi::isWebEvalRequest(request));
  request.document = "/report.hxp/assets";
  EXPECT_TRUE(!hi::isWebEvalRequest(request));
  request.document = "/../report.hxp";
  EXPECT_TRUE(!hi::isWebEvalRequest(request));
  request.document = "/report.HXP";
  EXPECT_TRUE(hi::isWebEvalRequest(request));
  request.document = "/reports/Daily.Hxp/";
  EXPECT_TRUE(hi::isWebEvalRequest(request));
}

namespace {

// a scratch directory tree removed when the test ends
class ScratchDir {
public:
  ScratchDir() {
    const char* tmp = std::getenv("TMPDIR");
    std::string tmpl = std::string((tmp != nullptr && *tmp != '\0') ? tmp : "/tmp") + "/hobbes-www-XXXXXX";
    std::vector<char> buf(tmpl.begin(), tmpl.end());
    buf.push_back('\0');
    if (mkdtemp(buf.data()) == nullptr) {
      throw std::runtime_error("Unable to create a scratch directory");
    }
    dir = buf.data();
  }
  ~ScratchDir() {
    // remove the tree without following the links the tests create in it
    nftw(dir.c_str(), &removeEntry, 16, FTW_DEPTH | FTW_PHYS);
  }
  const std::string& path() const { return dir; }
  std::string operator/(const std::string& rel) const { return dir + "/" + rel; }

private:
  std::string dir;

  static int removeEntry(const char* path, const struct stat*, int, struct FTW*) {
    ::remove(path);
    return 0;
  }
};

void writeFile(const std::string& path, const std::string& content) {
  std::ofstream out(path.c_str());
  out << content;
}

void makeLink(const std::string& target, const std::string& link) {
  if (symlink(target.c_str(), link.c_str()) != 0) {
    throw std::runtime_error("Unable to create symlink " + link);
  }
}

// Work in another directory for a while. The directory left is held open and
// returned to with fchdir, which works even if it was renamed meanwhile. Later
// test groups launch hi and mock-proc relative to the working directory, so a
// failure to get back is not something to carry on from: restore() throws
// (failing the test), and if the directory still can't be restored when this
// goes out of scope the whole run is stopped.
class WorkingDirectory {
public:
  explicit WorkingDirectory(const std::string& dir) : prev(open(".", O_RDONLY | O_DIRECTORY | O_CLOEXEC)) {
    if (prev < 0) {
      throw std::runtime_error("Unable to open the working directory");
    }
    if (chdir(dir.c_str()) != 0) {
      close(prev);
      throw std::runtime_error("Unable to change directory to " + dir);
    }
  }
  ~WorkingDirectory() {
    if (prev >= 0 && fchdir(prev) != 0) {
      std::cerr << "FATAL: unable to restore the working directory: " << strerror(errno) << std::endl;
      std::abort();
    }
    if (prev >= 0) {
      close(prev);
    }
  }
  void restore() {
    if (fchdir(prev) != 0) {
      throw std::runtime_error(std::string("Unable to restore the working directory: ") + strerror(errno));
    }
    close(prev);
    prev = -1;
  }

  WorkingDirectory(const WorkingDirectory&) = delete;
  WorkingDirectory& operator=(const WorkingDirectory&) = delete;

private:
  int prev;
};

// give a directory its owner's full access back when the test is done with
// it, however it ends, so the scratch tree it is in can be removed
class RestoresAccess {
public:
  explicit RestoresAccess(std::string dir) : dir(std::move(dir)) {}
  ~RestoresAccess() { chmod(dir.c_str(), 0700); }
  RestoresAccess(const RestoresAccess&) = delete;
  RestoresAccess& operator=(const RestoresAccess&) = delete;

private:
  std::string dir;
};

std::string readAll(int fd) {
  std::string r;
  char buf[256];
  ssize_t n = 0;
  while ((n = read(fd, buf, sizeof(buf))) != 0) {
    if (n < 0) {
      if (errno == EINTR) { continue; }
      break;
    }
    r.append(buf, static_cast<size_t>(n));
  }
  return r;
}

// Run f on another thread and say whether it finished in time. A thread that
// doesn't is left behind, not joined: whatever it is stuck in (an open that
// blocks, a loop that never ends) then fails the test instead of hanging the
// run. f is copied into the thread and must own everything it touches (by
// value or shared_ptr), since the caller may be gone before it ends.
template <typename F>
bool finishesWithin(int seconds, F f) {
  auto done = std::make_shared<std::promise<void>>();
  std::future<void> finished = done->get_future();
  std::thread([done, f]() mutable {
    f();
    done->set_value();
  }).detach();
  return finished.wait_for(std::chrono::seconds(seconds)) == std::future_status::ready;
}

enum class Resolved { Accepted, Refused, Blocked };
Resolved resolveWithin(int seconds, const std::string& root, const std::string& rel) {
  auto accepted = std::make_shared<bool>(false);
  const bool finished = finishesWithin(seconds, [accepted, root, rel]() {
    hi::WWWFile file;
    *accepted = hi::resolveFileInRoot(root, rel, &file);
  });
  if (!finished) {
    return Resolved::Blocked;
  }
  return *accepted ? Resolved::Accepted : Resolved::Refused;
}

// what a send of a file through a pipe produced
struct Transfer {
  std::string received;
  off_t       sent = -1;
};

// Send size bytes of the file at path into a pipe with send, while another
// thread reads the pipe to its end. A pipe holds far less than the files
// used, so the sender has to wait for the reader over and over.
using SendFn = off_t (*)(int, int, off_t);
bool transferWithin(int seconds, SendFn send, const std::string& path, off_t size, std::shared_ptr<Transfer> t) {
  return finishesWithin(seconds, [send, path, size, t]() {
    int p[2];
    hi::FileDescriptor in(open(path.c_str(), O_RDONLY | O_CLOEXEC));
    if (!in.valid() || pipe(p) != 0) {
      return;
    }
    hi::FileDescriptor rd(p[0]);
    hi::FileDescriptor wr(p[1]);
    std::thread reader([&rd, &t]() { t->received = readAll(rd.get()); });
    const off_t sent = send(wr.get(), in.get(), size);
    wr.reset();
    reader.join();
    t->sent = sent;
  });
}

}

TEST(HTTP, ServesOnlyFilesWhoseRealPathStaysInTheRoot) {
  ScratchDir s;
  EXPECT_EQ(mkdir((s / "root").c_str(), 0700), 0);
  EXPECT_EQ(mkdir((s / "root/sub").c_str(), 0700), 0);
  writeFile(s / "root/notes.txt", "notes");
  writeFile(s / "root/sub/page.hxp", "<%= \"page\" %>");
  writeFile(s / "outside.txt", "secret");
  writeFile(s / "outside.hxp", "<%= \"untrusted\" %>");
  makeLink(s / "outside.txt", s / "root/escape.txt");
  makeLink(s / "outside.hxp", s / "root/escape.hxp");
  makeLink("../outside.txt", s / "root/relescape.txt");
  makeLink("..", s / "root/up");
  makeLink("notes.txt", s / "root/alias.txt");
  makeLink("sub/page.hxp", s / "root/page-source.txt");
  makeLink("notes.txt", s / "root/notes-as-page.hxp");
  makeLink(s / "root", s / "rootlink");

  std::string croot;
  EXPECT_TRUE(hi::canonicalPath(s / "root", &croot));

  hi::WWWFile file;
  EXPECT_TRUE(hi::resolveFileInRoot(s / "root", "notes.txt", &file));
  EXPECT_EQ(file.path, croot + "/notes.txt");
  EXPECT_TRUE(hi::resolveFileInRoot(s / "root", "sub/page.hxp", &file));
  EXPECT_EQ(file.path, croot + "/sub/page.hxp");

  // a link that stays inside the root is still served, by its target
  EXPECT_TRUE(hi::resolveFileInRoot(s / "root", "alias.txt", &file));
  EXPECT_EQ(file.path, croot + "/notes.txt");

  // a root reached through a symlink still contains its own files
  EXPECT_TRUE(hi::resolveFileInRoot(s / "rootlink", "notes.txt", &file));
  EXPECT_EQ(file.path, croot + "/notes.txt");

  // links out of the root, absolute or relative, file or directory
  EXPECT_TRUE(!hi::resolveFileInRoot(s / "root", "escape.txt", &file));
  EXPECT_TRUE(!hi::resolveFileInRoot(s / "root", "escape.hxp", &file));
  EXPECT_TRUE(!hi::resolveFileInRoot(s / "root", "relescape.txt", &file));
  EXPECT_TRUE(!hi::resolveFileInRoot(s / "root", "up/outside.txt", &file));
  EXPECT_TRUE(!hi::resolveFileInRoot(s / "root", "up/outside.hxp", &file));

  // links that would make the authentication gate and the runner disagree
  EXPECT_TRUE(!hi::resolveFileInRoot(s / "root", "page-source.txt", &file));
  EXPECT_TRUE(!hi::resolveFileInRoot(s / "root", "notes-as-page.hxp", &file));

  // directories, the root itself, missing files and a missing root
  EXPECT_TRUE(!hi::resolveFileInRoot(s / "root", "sub", &file));
  EXPECT_TRUE(!hi::resolveFileInRoot(s / "root", "", &file));
  EXPECT_TRUE(!hi::resolveFileInRoot(s / "root", "missing.txt", &file));
  EXPECT_TRUE(!hi::resolveFileInRoot(s / "nowhere", "notes.txt", &file));
}

// "<tmp>/root-secret" begins with the characters of "<tmp>/root" but is not
// inside it
TEST(HTTP, DoesNotServeFromASiblingWhoseNameExtendsTheRoots) {
  ScratchDir s;
  EXPECT_EQ(mkdir((s / "root").c_str(), 0700), 0);
  EXPECT_EQ(mkdir((s / "root-secret").c_str(), 0700), 0);
  writeFile(s / "root/x.txt", "public");
  writeFile(s / "root-secret/x.txt", "secret");
  makeLink("../root-secret/x.txt", s / "root/rel.txt");
  makeLink(s / "root-secret/x.txt", s / "root/abs.txt");
  makeLink("../root-secret", s / "root/sibling");
  makeLink(s / "root-secret", s / "secretlink");

  std::string croot;
  EXPECT_TRUE(hi::canonicalPath(s / "root", &croot));

  hi::WWWFile file;
  for (const std::string& root : {s / "root", s / "root/", s / "root/.", s / "root-secret/../root"}) {
    // as resolveFileInRoot is handed them, reduced or not
    for (const std::string& rel : {
             std::string("../root-secret/x.txt"), std::string("-secret/x.txt"),
             std::string("../root/../root-secret/x.txt"), std::string("./../root-secret/x.txt"),
             std::string("rel.txt"), std::string("abs.txt"), std::string("sibling/x.txt"),
             std::string("../secretlink/x.txt")}) {
      EXPECT_TRUE(!hi::resolveFileInRoot(root, rel, &file));
    }
    // as a client spells them
    for (const std::string& url : {
             std::string("/../root-secret/x.txt"), std::string("/root-secret/x.txt"),
             std::string("-secret/x.txt"), std::string("/-secret/x.txt"),
             std::string("//../root-secret/x.txt"), std::string("/x.txt/../../root-secret/x.txt"),
             std::string("/rel.txt"), std::string("/abs.txt"), std::string("/sibling/x.txt")}) {
      EXPECT_TRUE(!hi::findWWWFile({root}, url, &file));
    }
    EXPECT_TRUE(!file.fd.valid());

    EXPECT_TRUE(hi::findWWWFile({root}, "/x.txt", &file));
    EXPECT_EQ(file.path, croot + "/x.txt");
    EXPECT_EQ(readAll(file.fd.get()), std::string("public"));
    file = hi::WWWFile();
  }

  // and the sibling does serve its own file when it is the root
  EXPECT_TRUE(hi::findWWWFile({s / "root-secret"}, "/x.txt", &file));
  EXPECT_EQ(readAll(file.fd.get()), std::string("secret"));
}

// The descriptor handed back is the file that was checked, so nothing is
// opened by name afterwards.
TEST(HTTP, ResolvedFilesAreOpenDescriptorsOnTheCheckedFile) {
  ScratchDir s;
  EXPECT_EQ(mkdir((s / "root").c_str(), 0700), 0);
  EXPECT_EQ(mkdir((s / "root/sub").c_str(), 0700), 0);
  writeFile(s / "root/notes.txt", "notes");
  writeFile(s / "root/sub/inner.txt", "inner");
  writeFile(s / "outside.txt", "secret");
  makeLink("notes.txt", s / "root/alias.txt");
  makeLink("sub", s / "root/sublink");
  makeLink("..", s / "root/up");
  makeLink(s / "outside.txt", s / "root/escape.txt");

  std::string croot;
  EXPECT_TRUE(hi::canonicalPath(s / "root", &croot));

  const int openBefore = openDescriptors();
  {
    hi::WWWFile file;
    EXPECT_TRUE(hi::resolveFileInRoot(s / "root", "sub/inner.txt", &file));
    EXPECT_EQ(file.path, croot + "/sub/inner.txt");
    EXPECT_EQ(file.name, std::string("sub/inner.txt"));
    EXPECT_TRUE(file.fd.valid());

    struct stat byName;
    struct stat byFD;
    EXPECT_EQ(stat((s / "root/sub/inner.txt").c_str(), &byName), 0);
    EXPECT_EQ(fstat(file.fd.get(), &byFD), 0);
    EXPECT_TRUE(S_ISREG(byFD.st_mode));
    EXPECT_TRUE(byFD.st_dev == byName.st_dev && byFD.st_ino == byName.st_ino);

    // an ordinary blocking descriptor that a page's child processes don't inherit
    EXPECT_EQ(fcntl(file.fd.get(), F_GETFL) & O_NONBLOCK, 0);
    EXPECT_TRUE((fcntl(file.fd.get(), F_GETFD) & FD_CLOEXEC) != 0);

    // it stays the checked file whatever the name comes to mean
    EXPECT_EQ(rename((s / "root/sub").c_str(), (s / "root/moved").c_str()), 0);
    makeLink("..", s / "root/sub");
    writeFile(s / "inner.txt", "not this one");
    EXPECT_EQ(readAll(file.fd.get()), std::string("inner"));
    EXPECT_EQ(unlink((s / "root/sub").c_str()), 0);
    EXPECT_EQ(rename((s / "root/moved").c_str(), (s / "root/sub").c_str()), 0);

    // links inside the root are resolved first and opened by their target
    hi::WWWFile alias;
    EXPECT_TRUE(hi::resolveFileInRoot(s / "root", "alias.txt", &alias));
    EXPECT_EQ(alias.path, croot + "/notes.txt");
    EXPECT_EQ(alias.name, std::string("alias.txt"));
    EXPECT_EQ(readAll(alias.fd.get()), std::string("notes"));
    hi::WWWFile viaLink;
    EXPECT_TRUE(hi::resolveFileInRoot(s / "root", "sublink/inner.txt", &viaLink));
    EXPECT_EQ(viaLink.path, croot + "/sub/inner.txt");

    // replacing a held file closes the one it replaces
    alias = std::move(viaLink);
    EXPECT_TRUE(alias.fd.valid() && !viaLink.fd.valid());
  }

  // The open itself follows no link, at the last segment or before it. That
  // is what a path looks like if a link is swapped in after the realpath
  // check, so the swap gets a refusal and not the link's target.
  EXPECT_TRUE(hi::openRegularFileBeneath(croot, "notes.txt").valid());
  EXPECT_TRUE(hi::openRegularFileBeneath(croot, "sub/inner.txt").valid());
  EXPECT_TRUE(!hi::openRegularFileBeneath(croot, "alias.txt").valid());
  EXPECT_TRUE(!hi::openRegularFileBeneath(croot, "escape.txt").valid());
  EXPECT_TRUE(!hi::openRegularFileBeneath(croot, "sublink/inner.txt").valid());
  EXPECT_TRUE(!hi::openRegularFileBeneath(croot, "up/outside.txt").valid());
  EXPECT_TRUE(!hi::openRegularFileBeneath(croot, "../outside.txt").valid());
  EXPECT_TRUE(!hi::openRegularFileBeneath(croot, "sub/../notes.txt").valid());
  EXPECT_TRUE(!hi::openRegularFileBeneath(croot, "sub").valid());
  EXPECT_TRUE(!hi::openRegularFileBeneath(croot, "notes.txt/").valid());
  EXPECT_TRUE(!hi::openRegularFileBeneath(croot, "").valid());
  EXPECT_TRUE(!hi::openRegularFileBeneath(croot, "missing.txt").valid());
  EXPECT_TRUE(!hi::openRegularFileBeneath(s / "nowhere", "notes.txt").valid());

  // every descriptor opened above, for an answer of either kind, was closed
  EXPECT_EQ(openDescriptors(), openBefore);
}

// A FIFO has no writer here, so opening it for reading in the ordinary way
// blocks, and the web server has one thread. Each resolve runs on a thread
// that is abandoned if it doesn't answer, so a resolve that blocks anywhere
// fails this test and does not hang it.
TEST(HTTP, RefusesAFIFOInTheRootWithoutBlocking) {
  ScratchDir s;
  EXPECT_EQ(mkdir((s / "root").c_str(), 0700), 0);
  EXPECT_EQ(mkfifo((s / "root/pipe").c_str(), 0600), 0);
  EXPECT_EQ(mkfifo((s / "root/pipe.hxp").c_str(), 0600), 0);
  makeLink("pipe", s / "root/pipe-alias");
  writeFile(s / "root/notes.txt", "notes");

  std::string croot;
  EXPECT_TRUE(hi::canonicalPath(s / "root", &croot));

  const int openBefore = openDescriptors();
  EXPECT_TRUE(resolveWithin(10, s / "root", "pipe") == Resolved::Refused);
  EXPECT_TRUE(resolveWithin(10, s / "root", "pipe.hxp") == Resolved::Refused);
  EXPECT_TRUE(resolveWithin(10, s / "root", "pipe-alias") == Resolved::Refused);
  EXPECT_TRUE(resolveWithin(10, s / "root", "pipe/x") == Resolved::Refused);
  EXPECT_TRUE(resolveWithin(10, s / "root", "notes.txt") == Resolved::Accepted);

  // The open is what must not block: a FIFO swapped in for a checked file is
  // met there first, with no stat ahead of it. (Called directly: had the open
  // blocked, a check above would have failed before this line.)
  EXPECT_TRUE(!hi::openRegularFileBeneath(croot, "pipe").valid());
  EXPECT_EQ(openDescriptors(), openBefore);
}

// hi needs to search the directories on the way to a file, not to list them
TEST(HTTP, ServesThroughDirectoriesThatCanOnlyBeSearched) {
  ScratchDir s;
  EXPECT_EQ(mkdir((s / "root").c_str(), 0700), 0);
  EXPECT_EQ(mkdir((s / "root/sub").c_str(), 0700), 0);
  writeFile(s / "root/sub/inner.txt", "inner");
  writeFile(s / "root/sub/unreadable.txt", "hidden");
  EXPECT_EQ(chmod((s / "root/sub/unreadable.txt").c_str(), 0000), 0);

  // destroyed before s, innermost last: root is made accessible again first
  RestoresAccess restoreSub(s / "root/sub");
  RestoresAccess restoreRoot(s / "root");
  EXPECT_EQ(chmod((s / "root/sub").c_str(), 0300), 0);
  EXPECT_EQ(chmod((s / "root").c_str(), 0300), 0);

#if defined(O_SEARCH) || defined(O_PATH)
  hi::WWWFile file;
  EXPECT_TRUE(hi::resolveFileInRoot(s / "root", "sub/inner.txt", &file));
  EXPECT_EQ(readAll(file.fd.get()), std::string("inner"));
#endif
  // the file itself does have to be readable (nothing is unreadable to root)
  if (geteuid() != 0) {
    hi::WWWFile unreadable;
    EXPECT_TRUE(!hi::resolveFileInRoot(s / "root", "sub/unreadable.txt", &unreadable));
  }
}

// The body of a static file. The loop that sends it has to end whatever
// happens to the file meanwhile, because nothing else runs until it does.
TEST(HTTP, SendsAFileWholeAndStopsWhereAShrunkenOneEnds) {
  ScratchDir s;
  std::string big;
  big.reserve(3 * 1024 * 1024 + 17);
  for (size_t i = 0; big.size() < 3 * 1024 * 1024 + 17; ++i) {
    big.push_back(static_cast<char>((i * 131 + (i >> 9)) & 0xff));
  }
  writeFile(s / "big.bin", big);
  writeFile(s / "empty.bin", "");

  // both loops are run by name: sendFileBytes is the kernel's sendfile on
  // Linux and the copy elsewhere
#ifdef __linux__
  EXPECT_TRUE(hi::sendsFilesWithSendfile);
#else
  EXPECT_TRUE(!hi::sendsFilesWithSendfile);
#endif

  const off_t size = static_cast<off_t>(big.size());
  const int openBefore = openDescriptors();

  // sendfile refuses to write to a descriptor opened for appending (EINVAL);
  // the file is then copied, not dropped
  {
    hi::FileDescriptor in(open((s / "big.bin").c_str(), O_RDONLY | O_CLOEXEC));
    hi::FileDescriptor out(open((s / "appended.bin").c_str(), O_WRONLY | O_CREAT | O_APPEND | O_CLOEXEC, 0600));
    EXPECT_TRUE(in.valid() && out.valid());
    EXPECT_EQ(hi::sendFileBytes(out.get(), in.get(), size), size);
    out.reset();
    hi::FileDescriptor copy(open((s / "appended.bin").c_str(), O_RDONLY | O_CLOEXEC));
    EXPECT_TRUE(copy.valid());
    EXPECT_TRUE(readAll(copy.get()) == big);
  }

  for (SendFn send : {&hi::sendFileBytes, &hi::copyFileBytes}) {
    // all of it, byte for byte
    auto whole = std::make_shared<Transfer>();
    EXPECT_TRUE(transferWithin(30, send, s / "big.bin", size, whole));
    EXPECT_EQ(whole->sent, size);
    EXPECT_TRUE(whole->received == big);

    // only as much as asked for
    auto part = std::make_shared<Transfer>();
    EXPECT_TRUE(transferWithin(30, send, s / "big.bin", 100001, part));
    EXPECT_EQ(part->sent, static_cast<off_t>(100001));
    EXPECT_TRUE(part->received == big.substr(0, 100001));

    // A file that is shorter than the size taken from it earlier, which is
    // what truncating it after the fstat leaves: what there is gets sent and
    // the send ends, where it once went round forever.
    auto shrunk = std::make_shared<Transfer>();
    EXPECT_TRUE(transferWithin(30, send, s / "big.bin", size + 500000, shrunk));
    EXPECT_EQ(shrunk->sent, size);
    EXPECT_TRUE(shrunk->received == big);

    auto emptied = std::make_shared<Transfer>();
    EXPECT_TRUE(transferWithin(30, send, s / "empty.bin", 4096, emptied));
    EXPECT_EQ(emptied->sent, static_cast<off_t>(0));
    EXPECT_TRUE(emptied->received.empty());
  }
  EXPECT_EQ(openDescriptors(), openBefore);
}

// The authentication gate classifies the URL and the server classifies the
// file it found. Where names differ only by case they must agree, on a
// filesystem that folds case (where /page.HXP opens page.hxp) and on one
// that doesn't: a .hxp file in any case is a page, never a download.
TEST(HTTP, ClassifiesAnyCaseOfTheHxpExtensionAsAPageOnBothSides) {
  ScratchDir s;
  EXPECT_EQ(mkdir((s / "root").c_str(), 0700), 0);
  writeFile(s / "root/page.hxp", "<%= \"page\" %>");
  writeFile(s / "root/Upper.HXP", "<%= \"upper\" %>");
  writeFile(s / "root/notes.txt", "notes");
  makeLink("page.hxp", s / "root/source.txt");
  makeLink("Upper.HXP", s / "root/upper-source.txt");

  HTTPRequest request;
  hi::WWWFile file;
  int found = 0;
  for (const std::string& url : {
           std::string("/page.hxp"), std::string("/page.HXP"), std::string("/PAGE.hxp"),
           std::string("/Page.Hxp"), std::string("/page.hXp?x=1"), std::string("/page.HXP/"),
           std::string("/Upper.HXP"), std::string("/upper.hxp"), std::string("/UPPER.Hxp")}) {
    // whether or not this spelling names a file here, it needs authentication
    request.document = url;
    EXPECT_TRUE(hi::isWebEvalRequest(request));
    // and if it does, the file is run as a page and not sent as text
    if (hi::findWWWFile({s / "root"}, str::lsplit(url, "?").first, &file)) {
      EXPECT_TRUE(hi::isHxpPath(file.path));
      ++found;
    }
  }
  // each file is found at least by its own spelling
  EXPECT_TRUE(found >= 2);

  // spellings that pass the gate unauthenticated never reach a page's source
  for (const std::string& url : {
           std::string("/source.txt"), std::string("/SOURCE.TXT"), std::string("/upper-source.txt"),
           std::string("/page.hxp/."), std::string("/page.hxp."), std::string("/page.hxp%00"),
           std::string("/page.hxp/..namedfork/data"), std::string("/page.hxp/..namedfork/rsrc"),
           std::string("/page.hx"), std::string("/page.hxp~"), std::string("/page.hxp.txt")}) {
    request.document = url;
    if (!hi::isWebEvalRequest(request)) {
      EXPECT_TRUE(!hi::findWWWFile({s / "root"}, url, &file));
    }
  }

  // and an ordinary file is still an ordinary file
  request.document = "/notes.txt";
  EXPECT_TRUE(!hi::isWebEvalRequest(request));
  EXPECT_TRUE(hi::findWWWFile({s / "root"}, "/notes.txt", &file));
  EXPECT_TRUE(!hi::isHxpPath(file.path));
}

TEST(HTTP, NeverServesFromTheWorkingDirectory) {
  ScratchDir s;
  EXPECT_EQ(mkdir((s / "www").c_str(), 0700), 0);
  EXPECT_EQ(mkdir((s / "www/htdocs").c_str(), 0700), 0);
  writeFile(s / "web-eval.secret", "secret");
  writeFile(s / "cwd.hxp", "<%= \"untrusted\" %>");
  writeFile(s / "init.hob", "x = 1");
  writeFile(s / "www/htdocs/page.hxp", "<%= \"page\" %>");
  writeFile(s / "www/htdocs/index.html", "index");

  const std::vector<std::string> htdocs = hi::wwwRoots("htdocs", s / "no-exe-dir/bin");
  const std::vector<std::string> sys    = hi::wwwRoots("sys",    s / "no-exe-dir/bin");
  for (const auto& r : htdocs) {
    EXPECT_TRUE(r != "." && r != "./");
  }

  std::string croot;
  EXPECT_TRUE(hi::canonicalPath(s / "www/htdocs", &croot));

  // the roots are relative to the working directory, so look up from inside
  // the scratch tree, and check nothing until the directory is restored: a
  // failed check throws, and the tests after this one must not start there
  bool secret = false, cwdHxp = false, initHob = false, page = false, index = false, nul = false, up = false;
  std::string pagePath, indexPath;
  {
    WorkingDirectory cwd(s.path());
    hi::WWWFile file;
    secret = hi::findWWWFile(htdocs, "/web-eval.secret", &file);
    cwdHxp = hi::findWWWFile(htdocs, "/cwd.hxp", &file);
    initHob = hi::findWWWFile(sys, "init.hob", &file);
    page = hi::findWWWFile(htdocs, "/page.hxp", &file);
    pagePath = file.path;
    index = hi::findWWWFile(htdocs, "/index.html", &file);
    indexPath = file.path;
    nul = hi::findWWWFile(htdocs, std::string("/page.hxp\0.txt", 14), &file);
    up = hi::findWWWFile(htdocs, "/../web-eval.secret", &file);
    cwd.restore();
  }

  EXPECT_TRUE(!secret);
  EXPECT_TRUE(!cwdHxp);
  EXPECT_TRUE(!initHob);
  EXPECT_TRUE(page);
  EXPECT_EQ(pagePath, croot + "/page.hxp");
  EXPECT_TRUE(index);
  EXPECT_EQ(indexPath, croot + "/index.html");
  EXPECT_TRUE(!nul);
  EXPECT_TRUE(!up);
}

TEST(HTTP, RejectsOversizedRequestLineWithoutDispatch) {
  int requests = 0;
  RegisteredHTTPListener listener(installHTTPD(0, &countRequest, &requests));

  int client = connectHTTPClient(listener.get());

  std::string request(8193, 'G');
  EXPECT_EQ(send(client, request.data(), request.size(), 0), static_cast<ssize_t>(request.size()));
  EXPECT_TRUE(stepEventLoop(1000)); // accept
  EXPECT_TRUE(stepEventLoop(1000)); // reject request data
  EXPECT_EQ(requests, 0);
  close(client);
}

TEST(HTTP, RejectsInvalidOrOversizedContentLengthWithoutDispatch) {
  int requests = 0;
  RegisteredHTTPListener listener(installHTTPD(0, &countRequest, &requests));

  for (const std::string& length : {
           std::string("-1"),
           std::string("67108865"),
           std::string("99999999999999999999999999")}) {
    int client = connectHTTPClient(listener.get());
    const std::string request =
        "POST / HTTP/1.1\r\nContent-Length: " + length + "\r\n\r\n";
    EXPECT_EQ(send(client, request.data(), request.size(), 0),
              static_cast<ssize_t>(request.size()));
    EXPECT_TRUE(stepEventLoop(1000)); // accept
    EXPECT_TRUE(stepEventLoop(1000)); // reject the completed headers
    EXPECT_EQ(requests, 0);
    close(client);
  }
}

namespace {
// sets the request body limit for one test and restores it after
struct HTTPBodyLimit {
  size_t saved;
  explicit HTTPBodyLimit(size_t n) : saved(maxHTTPRequestBodyBytes()) { setMaxHTTPRequestBodyBytes(n); }
  ~HTTPBodyLimit() { setMaxHTTPRequestBodyBytes(this->saved); }
};
}

TEST(HTTP, RequestBodyLimitCanBeSet) {
  EXPECT_EQ(maxHTTPRequestBodyBytes(), size_t(64) * 1024 * 1024);

  std::vector<std::string> bodies;
  RegisteredHTTPListener listener(installHTTPD(0, &recordRequestBody, &bodies));
  const auto headers = [](size_t n) { return "POST / HTTP/1.1\r\nContent-Length: " + std::to_string(n) + "\r\n\r\n"; };
  // what comes of a request with a body of n bytes: is it given to the handler?
  const auto dispatched = [&](size_t n) {
    const size_t before = bodies.size();
    const std::string body(n, 'x');
    hi::FileDescriptor client(connectHTTPClient(listener.get()));
    const std::string request = headers(n) + body;
    EXPECT_EQ(send(client.get(), request.data(), request.size(), 0), static_cast<ssize_t>(request.size()));
    for (int i = 0; i < 4 && bodies.size() == before; ++i) {
      stepEventLoopBriefly();
    }
    EXPECT_TRUE(bodies.size() == before || bodies.back() == body);
    return bodies.size() > before;
  };

  {
    HTTPBodyLimit limit(16);
    EXPECT_TRUE(dispatched(16));
    EXPECT_FALSE(dispatched(17));

    // a request whose headers were accepted keeps the limit it was accepted under
    hi::FileDescriptor client(connectHTTPClient(listener.get()));
    const std::string h = headers(10);
    EXPECT_EQ(send(client.get(), h.data(), h.size(), 0), static_cast<ssize_t>(h.size()));
    EXPECT_TRUE(stepEventLoop(1000)); // accept
    EXPECT_TRUE(stepEventLoop(1000)); // read the headers
    setMaxHTTPRequestBodyBytes(0);
    const size_t before = bodies.size();
    EXPECT_EQ(send(client.get(), "0123456789", 10, 0), static_cast<ssize_t>(10));
    EXPECT_TRUE(stepEventLoop(1000));
    EXPECT_EQ(bodies.size(), before + 1);
    EXPECT_EQ(bodies.back(), std::string("0123456789"));

    // 0 leaves only requests with no body
    EXPECT_TRUE(dispatched(0));
    EXPECT_FALSE(dispatched(1));
  }
  EXPECT_TRUE(dispatched(17));
}

TEST(HTTP, DispatchesAZeroLengthRequestBody) {
  int requests = 0;
  RegisteredHTTPListener listener(installHTTPD(0, &countRequest, &requests));
  int client = connectHTTPClient(listener.get());
  const std::string request =
      "POST / HTTP/1.1\r\nContent-Length: 0\r\n\r\n";

  EXPECT_EQ(send(client, request.data(), request.size(), 0),
            static_cast<ssize_t>(request.size()));
  EXPECT_TRUE(stepEventLoop(1000)); // accept
  EXPECT_TRUE(stepEventLoop(1000)); // dispatch the completed request
  EXPECT_EQ(requests, 1);
  close(client);
}

// The blank line that ends the headers is "\r\n"; the body begins after its
// '\n' (which was once read as the body's first byte). Header names match in
// any case, as proxies bridging from HTTP/2 send them in lower case.
TEST(HTTP, ReadsTheBodyNamedByAnyCaseOfContentLength) {
  for (const std::string& name : {std::string("Content-Length"), std::string("content-length")}) {
    std::vector<std::string> bodies;
    RegisteredHTTPListener listener(installHTTPD(0, &recordRequestBody, &bodies));
    int client = connectHTTPClient(listener.get());
    const std::string request =
        "POST / HTTP/1.1\r\n" + name + ": 5\r\n\r\nhello";

    EXPECT_EQ(send(client, request.data(), request.size(), 0),
              static_cast<ssize_t>(request.size()));
    for (int i = 0; i < 4 && bodies.empty(); ++i) {
      EXPECT_TRUE(stepEventLoop(1000));
    }
    EXPECT_EQ(bodies.size(), static_cast<size_t>(1));
    if (!bodies.empty()) {
      EXPECT_EQ(bodies[0], std::string("hello"));
    }
    close(client);
  }
}

namespace {

void recordSendTimeout(const HTTPRequest &, int fd, void *ud) {
  socklen_t size = sizeof(timeval);
  getsockopt(fd, SOL_SOCKET, SO_SNDTIMEO, ud, &size);
}

// A connected pair of loopback TCP sockets that between them hold little, so
// that a megabyte sent to a peer that is not reading has to wait for it. The
// sending side is blocking and has the send timeout given, which is how an
// HTTP connection reaches the code that writes a reply (with a timeout of
// seconds, where this one is a fraction of one).
struct ReplySockets {
  hi::FileDescriptor sender;
  hi::FileDescriptor peer;
};
std::shared_ptr<ReplySockets> replySockets(int sendTimeoutMS) {
  const int small = 8192;

  // a receive buffer size is inherited from the listening socket
  hi::FileDescriptor l(socket(AF_INET, SOCK_STREAM, 0));
  sockaddr_in address = {};
  address.sin_family = AF_INET;
  address.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
  if (!l.valid() ||
      setsockopt(l.get(), SOL_SOCKET, SO_RCVBUF, &small, sizeof(small)) != 0 ||
      bind(l.get(), reinterpret_cast<sockaddr*>(&address), sizeof(address)) != 0 ||
      listen(l.get(), 1) != 0) {
    throw std::runtime_error("Unable to listen on loopback");
  }

  auto r = std::make_shared<ReplySockets>();
  r->sender.reset(socket(AF_INET, SOCK_STREAM, 0));
  timeval timeout = {};
  timeout.tv_sec  = sendTimeoutMS / 1000;
  timeout.tv_usec = (sendTimeoutMS % 1000) * 1000;
  address.sin_port = htons(boundIPv4Port(l.get()));
  if (!r->sender.valid() ||
      setsockopt(r->sender.get(), SOL_SOCKET, SO_SNDBUF, &small, sizeof(small)) != 0 ||
      setsockopt(r->sender.get(), SOL_SOCKET, SO_SNDTIMEO, &timeout, sizeof(timeout)) != 0 ||
      connect(r->sender.get(), reinterpret_cast<sockaddr*>(&address), sizeof(address)) != 0) {
    throw std::runtime_error("Unable to connect over loopback");
  }
  r->peer.reset(accept(l.get(), nullptr, nullptr));
  if (!r->peer.valid()) {
    throw std::runtime_error("Unable to accept over loopback");
  }
  return r;
}

// the three ways a reply's bytes are written
off_t writeFileBytes(int out, int in, off_t size) {
  const std::string bytes = readAll(in);
  const size_t n = std::min(bytes.size(), static_cast<size_t>(size));
  hi::write(out, bytes.data(), n);
  return -1; // (it does not say how much went)
}

// Send a request to a server on this thread's event loop, and return all that
// it answers before it closes the connection. The client is on a thread of
// its own: the server writes a whole reply with blocking sends, and one that
// does not fit the socket buffers needs somebody reading it meanwhile.
std::string wholeAnswerTo(int listener, const std::string& request) {
  const uint16_t port = boundIPv4Port(listener);
  std::string reply;
  std::atomic<bool> done{false};
  std::thread client([&reply, &done, port, &request]() {
    hi::FileDescriptor s(socket(AF_INET, SOCK_STREAM, 0));
    sockaddr_in address = {};
    address.sin_family = AF_INET;
    address.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
    address.sin_port = htons(port);
    timeval patience = {};
    patience.tv_sec = 30; // fail, not hang, if no reply comes
    setsockopt(s.get(), SOL_SOCKET, SO_RCVTIMEO, &patience, sizeof(patience));
    if (connect(s.get(), reinterpret_cast<sockaddr*>(&address), sizeof(address)) == 0 &&
        send(s.get(), request.data(), request.size(), 0) == static_cast<ssize_t>(request.size())) {
      char buf[4096];
      ssize_t n = 0;
      while ((n = recv(s.get(), buf, sizeof(buf), 0)) > 0) {
        reply.append(buf, static_cast<size_t>(n));
      }
    }
    done = true;
  });
  while (!done.load()) {
    stepEventLoop(10, [&done]() { return done.load(); });
  }
  client.join();
  return reply;
}

// how many fresh type variable names have been handed out so far (this takes
// one itself)
size_t freshNamesMade() {
  const std::string n = freshName(); // ".t<count>"
  return static_cast<size_t>(std::stoul(n.substr(2)));
}

}

// A handler may write its reply with blocking sends, which hold the event
// loop (and everything else the process serves) until they are done. Every
// connection comes with a limit on how long one such send can wait for a
// client that is not reading.
TEST(HTTP, GivesEveryConnectionASendTimeout) {
  timeval sendTimeout = {};
  RegisteredHTTPListener listener(installHTTPD(0, &recordSendTimeout, &sendTimeout));
  int client = connectHTTPClient(listener.get());

  const std::string request = "GET / HTTP/1.0\r\n\r\n";
  EXPECT_EQ(send(client, request.data(), request.size(), 0), static_cast<ssize_t>(request.size()));
  for (int i = 0; i < 4 && sendTimeout.tv_sec == 0 && sendTimeout.tv_usec == 0; ++i) {
    stepEventLoopBriefly();
  }
  EXPECT_TRUE(sendTimeout.tv_sec > 0 || sendTimeout.tv_usec > 0);
  // short enough to be a bound on one stalled send
  EXPECT_TRUE(sendTimeout.tv_sec <= 60);
  close(client);
}

// hi -w writes a reply from inside the event loop. When a send times out,
// the client having taken nothing for that long, the reply ends there: the
// writers once took EAGAIN as a reason to try again (or to wait, with no
// limit, until the client could take more), and so a client that asked for
// a page and never read it held the whole process for as long as it liked.
TEST(HTTP, EndsAReplyWhenASendToItsClientTimesOut) {
  ScratchDir s;
  std::string big;
  big.reserve(1024 * 1024);
  for (size_t i = 0; big.size() < 1024 * 1024; ++i) {
    big.push_back(static_cast<char>((i * 131 + (i >> 9)) & 0xff));
  }
  writeFile(s / "big.bin", big);
  const std::string path = s / "big.bin";
  const off_t size = static_cast<off_t>(big.size());

  for (SendFn send : {&hi::sendFileBytes, &hi::copyFileBytes, &writeFileBytes}) {
    // a client that reads nothing: the send comes back, well short of the end
    {
      std::shared_ptr<ReplySockets> c = replySockets(200);
      auto sent = std::make_shared<off_t>(-2);
      const bool returned = finishesWithin(15, [c, sent, send, path, size]() {
        hi::FileDescriptor in(open(path.c_str(), O_RDONLY | O_CLOEXEC));
        *sent = send(c->sender.get(), in.get(), size);
        // the reply is over, as when the server closes the connection
        c->sender.reset();
      });
      EXPECT_TRUE(returned);
      if (returned) {
        // what did go is the start of the file, and all that was said to go
        const std::string received = readAll(c->peer.get());
        EXPECT_TRUE(received.size() < big.size());
        EXPECT_TRUE(received == big.substr(0, received.size()));
        if (*sent != -1) {
          EXPECT_EQ(*sent, static_cast<off_t>(received.size()));
        }
      }
    }

    // a client that does read is sent all of it, timeout or no
    // (a timeout long enough that a reader held up on a busy machine isn't taken for one that stopped)
    {
      std::shared_ptr<ReplySockets> c = replySockets(10000);
      auto received = std::make_shared<std::string>();
      const bool returned = finishesWithin(60, [c, received, send, path, size]() {
        std::thread reader([&c, &received]() { *received = readAll(c->peer.get()); });
        hi::FileDescriptor in(open(path.c_str(), O_RDONLY | O_CLOEXEC));
        send(c->sender.get(), in.get(), size);
        c->sender.reset();
        reader.join();
      });
      EXPECT_TRUE(returned);
      if (returned) {
        EXPECT_TRUE(*received == big);
      }
    }
  }
}

// With no index.html to serve, hi -w answers GET / with the type of every
// binding, and it needs no secret to ask. Each request once gave every
// polymorphic binding fresh type variables to be shown with, and left the
// types built out of them in the process-wide type memo for good: a few
// thousand entries (more than a megabyte) per request, until the memory ran
// out. The page now names the variables the same way every time, so that it
// builds the same types every time, and lets go of them when it is written.
TEST(HTTP, DefaultPageLeavesNothingInTheTypeMemo) {
  // somewhere with no www/htdocs/index.html, whatever the tests are run from
  ScratchDir s;
  WorkingDirectory in(s.path());

  cc c;
  hi::WWWServer www(0, &c);
  const std::string request = "GET / HTTP/1.0\r\n\r\n";

  const std::string first = wholeAnswerTo(www.listener(), request);
  EXPECT_TRUE(first.find("<title>hi process</title>") != std::string::npos);
  // polymorphic bindings are shown, with their variables named as before
  EXPECT_TRUE(first.find("<tr><td><b>id</b></td><td>(a) -&gt; a</td></tr>") != std::string::npos);

  // a type that only the memo holds, as those the page makes are
  std::weak_ptr<MonoType> memoOnly = TVar::make("HTTP.DefaultPageLeavesNothingInTheTypeMemo");
  EXPECT_TRUE(!memoOnly.expired());

  const size_t namesBefore = freshNamesMade();
  for (int i = 0; i < 3; ++i) {
    EXPECT_TRUE(wholeAnswerTo(www.listener(), request) == first);
  }
  // no fresh type variable was made for any of them (one name is the count's own)
  EXPECT_EQ(freshNamesMade() - namesBefore, static_cast<size_t>(1));
  // and what the memo alone held was let go of
  EXPECT_TRUE(memoOnly.expired());

  in.restore();
}

// A .hxp page writes its pieces to the client from compiled code. A client
// that goes away part of the way through is ordinary, and the page runs on to
// its end with what it cannot send dropped: the writes that fail are not
// thrown through the page, which would leave standard output pointing at the
// connection (and, on macOS, end the process).
TEST(HTTP, APageRunsToItsEndWhenItsClientHasGone) {
  ScratchDir s;
  EXPECT_EQ(mkdir((s / "www").c_str(), 0700), 0);
  EXPECT_EQ(mkdir((s / "www/htdocs").c_str(), 0700), 0);
  // more than a socket will buffer, and then a piece after it
  writeFile(s / "www/htdocs/big.hxp",
            "<%= concat([\"0123456789abcdef\" | _ <- [0..524287]]) %><%= \"the end\" %>");

  struct sigaction ignore {};
  struct sigaction saved {};
  ignore.sa_handler = SIG_IGN;
  sigaction(SIGPIPE, &ignore, &saved);

  struct stat outBefore {};
  struct stat outAfter {};
  bool tookSome = false;
  std::string next;
  {
    WorkingDirectory in(s.path());
    cc c;
    hi::WWWServer www(0, &c, {"Safe"}, true, "s3cret");
    const uint16_t port = boundIPv4Port(www.listener());
    fstat(STDOUT_FILENO, &outBefore);

    // a client that takes the first byte of the reply and then resets
    std::atomic<bool> done{false};
    std::thread client([&tookSome, &done, port]() {
      const std::string request = "GET /big.hxp HTTP/1.0\r\nX-Hobbes-Proxy-Secret: s3cret\r\n\r\n";
      hi::FileDescriptor c(socket(AF_INET, SOCK_STREAM, 0));
      sockaddr_in address = {};
      address.sin_family = AF_INET;
      address.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
      address.sin_port = htons(port);
      timeval patience = {};
      patience.tv_sec = 60;
      setsockopt(c.get(), SOL_SOCKET, SO_RCVTIMEO, &patience, sizeof(patience));
      char first = 0;
      if (connect(c.get(), reinterpret_cast<sockaddr*>(&address), sizeof(address)) == 0 &&
          send(c.get(), request.data(), request.size(), 0) == static_cast<ssize_t>(request.size())) {
        tookSome = recv(c.get(), &first, 1, 0) == 1;
      }
      linger reset = {};
      reset.l_onoff = 1;
      reset.l_linger = 0;
      setsockopt(c.get(), SOL_SOCKET, SO_LINGER, &reset, sizeof(reset));
      c.reset();
      done = true;
    });
    while (!done.load()) {
      stepEventLoop(10, [&done]() { return done.load(); });
    }
    client.join();
    // let the server come to the end of the reply it was writing
    stepEventLoopBriefly();

    fstat(STDOUT_FILENO, &outAfter);
    // and it goes on to serve the next client
    next = wholeAnswerTo(www.listener(), "GET / HTTP/1.0\r\n\r\n");
    in.restore();
  }
  sigaction(SIGPIPE, &saved, nullptr);

  EXPECT_TRUE(tookSome);
  EXPECT_TRUE(outBefore.st_dev == outAfter.st_dev && outBefore.st_ino == outAfter.st_ino);
  EXPECT_TRUE(next.find("<title>hi process</title>") != std::string::npos);
}

#if !defined(__APPLE__) // (an exception can't pass through compiled code there)
namespace {
[[noreturn]] int throwsInAReply() { throw std::runtime_error("this reply has failed"); }
}

// A page or a query that throws while its output goes to its client: standard
// output is put back where it was, and nothing is left open, as when it returns.
TEST(HTTP, AReplyThatThrowsPutsStdoutBack) {
  ScratchDir s;
  EXPECT_EQ(mkdir((s / "www").c_str(), 0700), 0);
  EXPECT_EQ(mkdir((s / "www/htdocs").c_str(), 0700), 0);
  writeFile(s / "www/htdocs/fails.hxp", "before <% _ = putStr(\"printed\") %><%= show(throwsInAReply()) %> after");

  struct stat outBefore {};
  fstat(STDOUT_FILENO, &outBefore);
  const auto stdoutIsBack = [&outBefore]() {
    struct stat out {};
    return fstat(STDOUT_FILENO, &out) == 0 && out.st_dev == outBefore.st_dev && out.st_ino == outBefore.st_ino;
  };
  // (whatever happens, the rest of the tests have their output)
  struct PutBack {
    hi::FileDescriptor out{dup(STDOUT_FILENO)};
    ~PutBack() { dup2(this->out.get(), STDOUT_FILENO); }
  } putBack;

  WorkingDirectory in(s.path());
  cc c;
  c.bind("throwsInAReply", &throwsInAReply);
  hi::WWWServer www(0, &c, {"Safe"}, true, "s3cret");
  const auto ask = [&www](const std::string& what) {
    return wholeAnswerTo(www.listener(), "GET " + what + " HTTP/1.0\r\nX-Hobbes-Proxy-Secret: s3cret\r\n\r\n");
  };

  for (const std::string& what : {std::string("/?throwsInAReply()"), std::string("/fails.hxp")}) {
    int open = 0;
    for (int i = 0; i < 4; ++i) {
      const std::string reply = ask(what);
      EXPECT_TRUE(stdoutIsBack());
      EXPECT_TRUE(reply.find("this reply has failed") != std::string::npos);
      // (what the page had printed and not yet sent is not sent ahead of the error)
      EXPECT_TRUE(reply.find("printed") == std::string::npos);
      if (i == 0) {
        open = openDescriptors();
      }
    }
    EXPECT_EQ(openDescriptors(), open);

    // and one that doesn't throw is as it was
    EXPECT_TRUE(ask("/?6*7").find("42") != std::string::npos);
    EXPECT_TRUE(stdoutIsBack());
    EXPECT_EQ(openDescriptors(), open);
  }
  in.restore();
}
#endif

namespace {
std::string translatedPage(const std::string& page) {
  std::istringstream in(page);
  std::ostringstream out;
  hi::translateHxpFile(in, out);
  return out.str();
}
}

// A page's text is written once, as it is, wherever the page ends: after a
// character of text, after "%>", or part of the way into a "<%".
TEST(HTTP, APageIsTranslatedToItsEnd) {
  const std::string open = "let _ = fdWriteChars(fd, \"";
  const std::string shut = "\") in ()";

  EXPECT_EQ(translatedPage(""), open + shut);
  EXPECT_EQ(translatedPage("a"), open + "a" + shut);
  EXPECT_EQ(translatedPage("hello\n"), open + "hello\\n" + shut);
  EXPECT_EQ(translatedPage("<%= x %>"), open + "\"); _ = fdWriteChars(fd,  x ); _ = fdWriteChars(fd, \"" + shut);
  EXPECT_EQ(translatedPage("a<% y = 1 %>b"), open + "a\");  y = 1 ; _ = fdWriteChars(fd, \"b" + shut);

  // a '<' that begins no "<%" is text, and so is what follows it
  EXPECT_EQ(translatedPage("<\"q"), open + "<\\\"q" + shut);
  EXPECT_EQ(translatedPage("<\n<b>"), open + "<\\n<b>" + shut);
  EXPECT_EQ(translatedPage("<<%= x %>"), open + "<\"); _ = fdWriteChars(fd,  x ); _ = fdWriteChars(fd, \"" + shut);
  EXPECT_EQ(translatedPage("x<"), open + "x<" + shut);
  EXPECT_EQ(translatedPage("x<%"), open + "x<%" + shut);

  // a '%' that begins no "%>" is a part of its expression
  EXPECT_EQ(translatedPage("<%= 5 % 3 %>"), open + "\"); _ = fdWriteChars(fd,  5 % 3 ); _ = fdWriteChars(fd, \"" + shut);
  EXPECT_EQ(translatedPage("<%= x %"), open + "\"); _ = fdWriteChars(fd,  x %) in ()");
  EXPECT_EQ(translatedPage("<%= x"), open + "\"); _ = fdWriteChars(fd,  x) in ()");
}

// and a page that is served is its text and the values of its expressions,
// each once and in order
TEST(HTTP, APageIsServedAsItsTextAndItsValues) {
  ScratchDir s;
  EXPECT_EQ(mkdir((s / "www").c_str(), 0700), 0);
  EXPECT_EQ(mkdir((s / "www/htdocs").c_str(), 0700), 0);
  writeFile(s / "www/htdocs/page.hxp", "a \"q\" <b>\n<%= \"mid\" %><% y = \"end\" %><%= y %>%>\n<");
  writeFile(s / "www/htdocs/empty.hxp", "");
  writeFile(s / "www/htdocs/value.hxp", "<%= \"v\" %>");

  struct PutBack {
    hi::FileDescriptor out{dup(STDOUT_FILENO)};
    ~PutBack() { dup2(this->out.get(), STDOUT_FILENO); }
  } putBack;

  WorkingDirectory in(s.path());
  cc c;
  hi::WWWServer www(0, &c, {"Safe"}, true, "s3cret");
  const auto ask = [&www](const std::string& what) {
    return wholeAnswerTo(www.listener(), "GET " + what + " HTTP/1.0\r\nX-Hobbes-Proxy-Secret: s3cret\r\n\r\n");
  };
  const std::string head = "HTTP 200 OK\nContent-Type: text/html\n\n";

  const std::string page  = ask("/page.hxp");
  const std::string empty = ask("/empty.hxp");
  const std::string value = ask("/value.hxp");
  in.restore();

  EXPECT_EQ(page, head + "a \"q\" <b>\nmidend%>\n<");
  EXPECT_EQ(empty, head);
  EXPECT_EQ(value, head + "v");
}

namespace {

// accept() as the listeners of the tests below call it (see
// setAcceptConnection): it fails with 'acceptFailsWith', while that is not 0,
// on the sockets 'acceptFailsOn', and is accept() for every other listener of
// the process
std::atomic<int>    acceptFailsOn[2];
std::atomic<int>    acceptFailsWith{0};
std::atomic<size_t> acceptsFailed[2];

int acceptThatFails(int s) {
  const int err = acceptFailsWith.load();
  if (err != 0) {
    for (size_t i = 0; i < 2; ++i) {
      if (s == acceptFailsOn[i].load()) {
        ++acceptsFailed[i];
        errno = err;
        return -1;
      }
    }
  }
  return ::accept(s, nullptr, nullptr);
}

// what the library's listeners have said about accepting (it is given to
// this, and not written to standard error: see setAcceptPauseLine)
std::mutex  acceptPauseLinesMutex;
std::string acceptPauseLines;

void noteAcceptPauseLine(const std::string& line) {
  std::lock_guard<std::mutex> lock(acceptPauseLinesMutex);
  acceptPauseLines += line + "\n";
}

size_t acceptPauseLinesWith(const std::string& what) {
  std::lock_guard<std::mutex> lock(acceptPauseLinesMutex);
  size_t n = 0;
  for (size_t i = acceptPauseLines.find(what); i != std::string::npos; i = acceptPauseLines.find(what, i + 1)) { ++n; }
  return n;
}

// for as long as this lives, accepting fails as said above and what is said
// about it is kept
struct FailingAccepts {
  FailingAccepts() {
    acceptFailsWith = 0;
    for (size_t i = 0; i < 2; ++i) {
      acceptFailsOn[i] = -1;
      acceptsFailed[i] = 0;
    }
    {
      std::lock_guard<std::mutex> lock(acceptPauseLinesMutex);
      acceptPauseLines.clear();
    }
    this->accept = setAcceptConnection(&acceptThatFails);
    this->line   = setAcceptPauseLine(&noteAcceptPauseLine);
  }
  ~FailingAccepts() {
    acceptFailsWith = 0;
    for (size_t i = 0; i < 2; ++i) {
      acceptFailsOn[i] = -1;
    }
    setAcceptPauseLine(this->line);
    setAcceptConnection(this->accept);
  }
  FailingAccepts(const FailingAccepts&) = delete;
  FailingAccepts& operator=(const FailingAccepts&) = delete;

  AcceptConnectionFn accept;
  AcceptPauseLineFn  line;
};

// the errors of accept() that say nothing about the next connection: it is
// just tried again
std::vector<int> acceptErrorsOfOneConnection() {
  std::vector<int> errs = {EINTR, EAGAIN, ECONNABORTED, ENETDOWN, EPROTO, ENOPROTOOPT, EHOSTDOWN, EHOSTUNREACH, EOPNOTSUPP, ENETUNREACH};
#ifdef ENONET
  errs.push_back(ENONET);
#endif
  return errs;
}

// one pass of this thread's event loop, with or without anything for it to do
void passEventLoop(int waitMS) {
  bool passed = false;
  stepEventLoop(waitMS, [&]() { const bool stop = passed; passed = true; return stop; });
}

// passes until 'done' says so, and whether it did before long
bool passEventLoopUntil(const std::function<bool()>& done) {
  const auto giveUp = std::chrono::steady_clock::now() + std::chrono::seconds(30);
  while (!done()) {
    if (std::chrono::steady_clock::now() > giveUp) { return false; }
    passEventLoop(10);
  }
  return true;
}

// Run 'f' on a thread of its own and fail the test with what it found wrong.
// An event loop and its timers belong to a thread, so nothing of a listener
// that 'f' makes is left on the loop that the other tests use.
void onAnEventLoopOfItsOwn(const std::function<void(std::vector<std::string>&)>& f) {
  std::vector<std::string> wrong;
  std::thread t([&]() {
    try {
      f(wrong);
    } catch (std::exception& ex) {
      wrong.push_back(std::string("exception: ") + ex.what());
    }
  });
  t.join();

  std::string all;
  for (const auto& w : wrong) {
    all += (all.empty() ? "" : "; ") + w;
  }
  if (!all.empty()) {
    throw std::runtime_error("not so: " + all);
  }
}
#define LISTENER_CHECK(p) \
  if (!(p)) { wrong.push_back(#p " (line " + std::to_string(__LINE__) + ")"); }

// a client that has sent a whole request, for as long as this lives
class TestPeer {
public:
  explicit TestPeer(int listener) : fd(connectHTTPClient(listener)) {
    const std::string request = "GET / HTTP/1.0\r\n\r\n";
    if (send(this->fd, request.data(), request.size(), 0) != static_cast<ssize_t>(request.size())) {
      close(this->fd);
      throw std::runtime_error("Unable to send an HTTP request");
    }
  }
  ~TestPeer() { close(this->fd); }
  TestPeer(const TestPeer&) = delete;
  TestPeer& operator=(const TestPeer&) = delete;

  // has the server closed its end (as it does when a request has been served)
  bool closedByServer() const {
    char b[64];
    ssize_t n = 0;
    do {
      n = recv(this->fd, b, sizeof(b), MSG_DONTWAIT);
    } while (n > 0);
    return n == 0;
  }
private:
  int fd;
};

// has the server let go of a connection that it served: nothing of it is
// left on the event loop then, nor its descriptor open
bool letGo(const TestPeer& p) {
  return p.closedByServer();
}

} // namespace

TEST(HTTP, ListenerHoldsOffAfterAnAcceptThatFails) {
  // A connection that accept() can't take (the process is out of descriptors,
  // say) stays waiting, and its socket readable. The event loop called the
  // listener's handler again on every pass for as long as that lasted, and
  // nothing said why a core was busy.
  //
  // (accept() is made to fail here, rather than by using up descriptors)
  onAnEventLoopOfItsOwn([](std::vector<std::string>& wrong) {
    FailingAccepts failing;
    auto failed = []() { return acceptsFailed[0].load(); };
    auto count  = &acceptPauseLinesWith;
    auto until  = &passEventLoopUntil;

    // How often a socket has been watched again. A failed accept() has the
    // handler not called until then, so however long a pass of the loop
    // takes there is at most one more failure than this, and a socket is
    // watched again only after a failure.
    const size_t watchedBefore = acceptPausesEnded();
    auto watchedAgain = [&]() { return acceptPausesEnded() - watchedBefore; };

    const std::string failure = "failed to accept a connection on the HTTP listener on descriptor ";
    const std::string again   = "accepting connections on the HTTP listener on descriptor ";

    // (a request that was served is one that the handler was given)
    int requests = 0;
    auto served = [&]() { return static_cast<size_t>(requests); };

    {
      RegisteredHTTPListener l(installHTTPD(0, &countRequest, &requests));
      acceptFailsOn[0] = l.get();
      acceptFailsWith  = EMFILE;
      TestPeer a(l.get());
      LISTENER_CHECK(until([&]() { return failed() >= 1; }));

      // the connection is still waiting, and the loop goes round: a pass
      // used to be a call (this many passes, so that it ends either way)
      for (size_t i = 0; i < 20; ++i) {
        passEventLoop(0);
      }
      LISTENER_CHECK(failed() <= 1 + watchedAgain());
      LISTENER_CHECK(watchedAgain() <= failed());
      LISTENER_CHECK(served() == 0);

      // the socket is watched again, and the connection is tried again, a
      // few times: the handler is called only if it is, and that it failed
      // is said once
      LISTENER_CHECK(until([&]() { return failed() >= 4; }));
      LISTENER_CHECK(watchedAgain() >= 3);
      LISTENER_CHECK(failed() <= 1 + watchedAgain());
      LISTENER_CHECK(count(failure + std::to_string(l.get()) + ": " + strerror(EMFILE)) == 1);
      LISTENER_CHECK(count(failure) == 1);

      // (and once more if it fails for another reason)
      {
        const size_t failedBefore = failed();
        acceptFailsWith = ENFILE;
        LISTENER_CHECK(until([&]() { return failed() >= failedBefore + 3; }));
        LISTENER_CHECK(count(failure + std::to_string(l.get()) + ": " + strerror(ENFILE)) == 1);
        LISTENER_CHECK(count(failure) == 2);
        LISTENER_CHECK(count(again) == 0);
      }

      // the connection is accepted once it can be, which is said as well,
      // and it is served as it would have been
      acceptFailsWith = 0;
      LISTENER_CHECK(until([&]() { return served() == 1; }));
      LISTENER_CHECK(until([&]() { return letGo(a); }));
      LISTENER_CHECK(count(again + std::to_string(l.get()) + " again") == 1);
      LISTENER_CHECK(count(failure) == 2);
      LISTENER_CHECK(failed() <= 1 + watchedAgain());
      LISTENER_CHECK(watchedAgain() <= failed());

      // so is the next one, with no more said and nothing left for a while
      {
        const size_t failedBefore = failed(), watchedSoFar = watchedAgain();
        TestPeer b(l.get());
        LISTENER_CHECK(until([&]() { return served() == 2; }));
        LISTENER_CHECK(until([&]() { return letGo(b); }));
        LISTENER_CHECK(failed() == failedBefore);
        LISTENER_CHECK(watchedAgain() == watchedSoFar);
        LISTENER_CHECK(count(failure) == 2);
        LISTENER_CHECK(count(again) == 1);
      }

      // an accept() that was interrupted, or found that the connection had
      // gone or failed, is just tried again: nothing is said and the socket
      // stays watched
      for (int err : acceptErrorsOfOneConnection()) {
        const size_t failedBefore = failed(), watchedSoFar = watchedAgain(), servedBefore = served();
        acceptFailsWith = err;
        TestPeer c(l.get());
        LISTENER_CHECK(until([&]() { return failed() >= failedBefore + 3; }));
        LISTENER_CHECK(watchedAgain() == watchedSoFar);
        acceptFailsWith = 0;
        LISTENER_CHECK(until([&]() { return served() == servedBefore + 1; }));
        LISTENER_CHECK(until([&]() { return letGo(c); }));
        LISTENER_CHECK(watchedAgain() == watchedSoFar);
      }
      LISTENER_CHECK(count(failure) == 2);
      LISTENER_CHECK(count(again) == 1);

      // a listener that is closed while its socket is not watched is
      // forgotten, and whatever has its descriptor next is left as it is
      // (accepting no longer fails by the time that the number is free)
      const size_t failedBefore = failed();
      acceptFailsWith = EMFILE;
      TestPeer d(l.get());
      LISTENER_CHECK(until([&]() { return failed() > failedBefore; }));
      acceptFailsWith  = 0;
      acceptFailsOn[0] = -1;
    }
    {
      const size_t servedBefore = served(), watchedSoFar = watchedAgain();
      RegisteredHTTPListener next(installHTTPD(0, &countRequest, &requests));
      acceptFailsOn[0] = next.get();
      TestPeer a(next.get());
      LISTENER_CHECK(until([&]() { return served() == servedBefore + 1; }));
      LISTENER_CHECK(until([&]() { return letGo(a); }));
      LISTENER_CHECK(count(again) == 1);

      // (the time comes with the socket that was closed nowhere to be
      // found, and this one is left and watched again like the first)
      const size_t failedBefore = failed();
      acceptFailsWith = EMFILE;
      TestPeer b(next.get());
      LISTENER_CHECK(until([&]() { return failed() >= failedBefore + 3; }));
      LISTENER_CHECK(watchedAgain() >= watchedSoFar + 2);
      acceptFailsWith = 0;
      LISTENER_CHECK(until([&]() { return served() == servedBefore + 2; }));
      LISTENER_CHECK(until([&]() { return letGo(b); }));
      LISTENER_CHECK(count(again + std::to_string(next.get()) + " again") >= 1);
      LISTENER_CHECK(count(again) == 2);
      LISTENER_CHECK(count(failure) == 4);
      acceptFailsOn[0] = -1;
    }
    LISTENER_CHECK(watchedAgain() <= failed());
    LISTENER_CHECK(count("can't ") == 0);
  });
}

TEST(HTTP, ListenersOfOneThreadEachHoldOffAfterAcceptsThatFail) {
  // Two listeners of one event loop that can't accept: the one timer of the
  // thread has both watched again, and each says once that it is failing and
  // once that it is accepting again.
  onAnEventLoopOfItsOwn([](std::vector<std::string>& wrong) {
    FailingAccepts failing;
    auto count = &acceptPauseLinesWith;
    auto until = &passEventLoopUntil;

    const size_t watchedBefore = acceptPausesEnded();
    auto watchedAgain = [&]() { return acceptPausesEnded() - watchedBefore; };
    auto failedOn     = [](size_t i) { return acceptsFailed[i].load(); };

    int requests[2] = {0, 0};
    RegisteredHTTPListener first(installHTTPD(0, &countRequest, &requests[0]));
    RegisteredHTTPListener second(installHTTPD(0, &countRequest, &requests[1]));
    const std::string failure[2] = {
      "failed to accept a connection on the HTTP listener on descriptor " + std::to_string(first.get()) + ": ",
      "failed to accept a connection on the HTTP listener on descriptor " + std::to_string(second.get()) + ": "
    };
    const std::string again[2] = {
      "accepting connections on the HTTP listener on descriptor " + std::to_string(first.get()) + " again",
      "accepting connections on the HTTP listener on descriptor " + std::to_string(second.get()) + " again"
    };

    acceptFailsOn[0] = first.get();
    acceptFailsOn[1] = second.get();
    acceptFailsWith  = EMFILE;
    TestPeer a(first.get());
    TestPeer b(second.get());

    // both are tried again and again, and neither more often than it is
    // watched again: each failure but a listener's first follows one of those
    LISTENER_CHECK(until([&]() { return failedOn(0) >= 4 && failedOn(1) >= 4; }));
    for (size_t i = 0; i < 20; ++i) {
      passEventLoop(0);
    }
    LISTENER_CHECK(failedOn(0) + failedOn(1) <= 2 + watchedAgain());
    LISTENER_CHECK(watchedAgain() <= failedOn(0) + failedOn(1));
    for (size_t i = 0; i < 2; ++i) {
      LISTENER_CHECK(count(failure[i] + strerror(EMFILE)) == 1);
      LISTENER_CHECK(count(failure[i]) == 1);
      LISTENER_CHECK(count(again[i]) == 0);
    }
    LISTENER_CHECK(requests[0] == 0 && requests[1] == 0);

    // and both accept once they can, which each says once
    acceptFailsWith = 0;
    LISTENER_CHECK(until([&]() { return requests[0] == 1 && requests[1] == 1; }));
    LISTENER_CHECK(until([&]() { return letGo(a) && letGo(b); }));
    for (size_t i = 0; i < 2; ++i) {
      LISTENER_CHECK(count(failure[i]) == 1);
      LISTENER_CHECK(count(again[i]) == 1);
    }
    LISTENER_CHECK(failedOn(0) + failedOn(1) <= 2 + watchedAgain());
    LISTENER_CHECK(count("can't ") == 0);
    acceptFailsOn[0] = -1;
    acceptFailsOn[1] = -1;
  });
}
