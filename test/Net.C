
#include "test.H"
#include <hobbes/eval/cmodule.H>
#include <hobbes/events/events.H>
#include <hobbes/hobbes.H>
#include <hobbes/ipc/net.H>
#include <hobbes/net.H>
#include <hobbes/util/codec.H>

#include <algorithm>
#include <atomic>
#include <cerrno>
#include <chrono>
#include <csignal>
#include <cstring>
#include <iostream>
#include <condition_variable>
#include <cstdlib>
#include <exception>
#include <functional>
#include <limits>
#include <memory>
#include <mutex>
#include <set>
#include <sstream>
#include <string>
#include <vector>
#include <thread>

#include <arpa/inet.h>
#include <dirent.h>
#include <fcntl.h>
#include <netdb.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <poll.h>
#include <sys/resource.h>
#include <sys/select.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/un.h>
#include <sys/wait.h>
#include <unwind.h>
#include <unistd.h>

// A test that installs a listener without authentication, or talks to one.
// A build with HOBBES_REQUIRE_NETREPL_AUTH refuses such a listener, so there
// the test is compiled but not run.
#ifdef HOBBES_REQUIRE_NETREPL_AUTH
#define TEST_UNAUTHENTICATED(G,N) [[maybe_unused]] static void test_##G##_##N()
#else
#define TEST_UNAUTHENTICATED(G,N) TEST(G,N)
#endif

using namespace hobbes;

// Forward declaration so the atexit cleanup can reach all server thread sets.
static void joinServerThreadsAtExit();

static cc &c() {
  static cc x;
  // Register the thread-join cleanup AFTER cc x is fully constructed, so at
  // process exit the handler runs before cc x is destroyed (atexit handlers
  // run in reverse registration order, interleaved with static destructors).
  static std::once_flag registered;
  std::call_once(registered, [] { std::atexit(joinServerThreadsAtExit); });
  return x;
}

// start a basic server to validate RPC communication
static int serverPort = -1;
static bool serverReady = false;
static std::mutex serverMtx;
static std::condition_variable serverStartup;
static std::atomic<bool> serverStop{false};
static std::thread serverThread;

static void runTestServer(int ps, int pe) {
  std::unique_lock<std::mutex> lk(serverMtx);
  serverPort = ps;
  while (serverPort < pe) {
    try {
      installNetREPL(serverPort, &c());
      serverReady = true;
      lk.unlock();
      serverStartup.notify_one();
      runEventLoop([&]{ return serverStop.load(); });
      return;
    } catch (std::exception &) {
      ++serverPort;
    }
  }
  serverPort = -1;
  serverReady = true;
  lk.unlock();
  serverStartup.notify_one();
}

int testServerPort() {
  if (serverPort < 0) {
    // If a previous attempt left a finished thread, join it before reassigning
    // (move-assigning into a joinable std::thread calls std::terminate).
    if (serverThread.joinable()) {
      serverThread.join();
    }
    std::unique_lock<std::mutex> lk(serverMtx);
    serverReady = false;
    serverThread = std::thread([] { return runTestServer(8765, 9500); });
    serverStartup.wait(lk, []{ return serverReady; });
    if (serverPort < 0) {
      throw std::runtime_error("Couldn't allocate port for test server");
    }
  }
  return serverPort;
}

// start a basic server with configurable hostname and port to validate RPC
// communication
static int serverPortWithHost = -1;
static bool serverWithHostReady = false;
static std::mutex serverMtxWithHost;
static std::condition_variable serverWithHostStartup;
static std::atomic<bool> serverWithHostStop{false};
static std::thread serverWithHostThread;
static std::string serverWithHostError;

static const std::string authenticatedServerSecret =
    "test-only-netrepl-shared-secret";
static int authenticatedServerPort = -1;
static bool authenticatedServerReady = false;
static std::mutex authenticatedServerMtx;
static std::condition_variable authenticatedServerStartup;
static std::atomic<bool> authenticatedServerStop{false};
static std::thread authenticatedServerThread;

// listeners that authenticate their peers with a custom NetREPLAuthenticator
// (defined with the tests that use them)
static std::atomic<bool> customAuthServerStop{false};
static std::thread customAuthServerThread;

static void runTestServerWithHost(int ps, int pe, const std::string &host) {
  std::unique_lock<std::mutex> lk(serverMtxWithHost);
  serverPortWithHost = ps;
  while (serverPortWithHost < pe) {
    try {
      installNetREPL(host, serverPortWithHost, &c());
      serverWithHostReady = true;
      lk.unlock();
      serverWithHostStartup.notify_one();
      runEventLoop([&]{ return serverWithHostStop.load(); });
      return;
    } catch (std::exception &ex) {
      // Only a port that could not be bound is worth trying the next port
      // for. Anything else -- the listener being refused, above all -- is
      // the answer, and is reported to the test that asked.
      const std::string why = ex.what();
      if (why.find("Unable to bind socket") == std::string::npos) {
        serverWithHostError = why;
        break;
      }
      ++serverPortWithHost;
    }
  }
  serverPortWithHost = -1;
  serverWithHostReady = true;
  lk.unlock();
  serverWithHostStartup.notify_one();
}

// The listener has no authenticator, so its host has to be a loopback one;
// the tests that leave the host out mean "whatever this one server listens on".
int testServerWithHostPort(const std::string &host = "127.0.0.1") {
  if (serverPortWithHost < 0) {
    if (serverWithHostThread.joinable()) {
      serverWithHostThread.join();
    }
    std::unique_lock<std::mutex> lk(serverMtxWithHost);
    serverWithHostReady = false;
    serverWithHostError.clear();
    serverWithHostThread = std::thread(
        [host] { return runTestServerWithHost(9501, 10500, host); });
    serverWithHostStartup.wait(lk, []{ return serverWithHostReady; });
    if (serverPortWithHost < 0) {
      throw std::runtime_error(
          "Couldn't start the test server on host '" + host + "': " +
          (serverWithHostError.empty() ? std::string("no port could be bound")
                                       : serverWithHostError));
    }
  }
  return serverPortWithHost;
}

static void runAuthenticatedTestServer(int ps, int pe) {
  std::unique_lock<std::mutex> lk(authenticatedServerMtx);
  authenticatedServerPort = ps;
  while (authenticatedServerPort < pe) {
    try {
      installNetREPL(authenticatedServerPort, &c(),
                     authenticatedServerSecret);
      authenticatedServerReady = true;
      lk.unlock();
      authenticatedServerStartup.notify_one();
      runEventLoop([&]{ return authenticatedServerStop.load(); });
      return;
    } catch (std::exception &) {
      ++authenticatedServerPort;
    }
  }
  authenticatedServerPort = -1;
  authenticatedServerReady = true;
  lk.unlock();
  authenticatedServerStartup.notify_one();
}

int testAuthenticatedServerPort() {
  if (authenticatedServerPort < 0) {
    if (authenticatedServerThread.joinable()) {
      authenticatedServerThread.join();
    }
    std::unique_lock<std::mutex> lk(authenticatedServerMtx);
    authenticatedServerReady = false;
    authenticatedServerThread = std::thread(
        [] { return runAuthenticatedTestServer(10501, 11500); });
    authenticatedServerStartup.wait(lk, []{ return authenticatedServerReady; });
    if (authenticatedServerPort < 0) {
      throw std::runtime_error(
          "Couldn't allocate port for authenticated test server");
    }
  }
  return authenticatedServerPort;
}

static void joinServerThreadsAtExit() {
  serverStop = true;
  serverWithHostStop = true;
  authenticatedServerStop = true;
  customAuthServerStop = true;
  if (customAuthServerThread.joinable()) {
    customAuthServerThread.join();
  }
  if (serverThread.joinable()) {
    serverThread.join();
  }
  if (serverWithHostThread.joinable()) {
    serverWithHostThread.join();
  }
  if (authenticatedServerThread.joinable()) {
    authenticatedServerThread.join();
  }
}

namespace {

class NullNetREPLServer : public Server {
public:
  void connect(int) override {}
  ExprPtr readExpr(const std::string &) override { return ExprPtr(); }
  MonoTypePtr prepare(int, exprid, const ExprPtr &,
                      const MonoTypePtr &) override {
    return MonoTypePtr();
  }
  void evaluate(int, exprid) override {}
  void disconnect(int) override {}
};

class RegisteredListener {
public:
  explicit RegisteredListener(int fd) : fd(fd) {}
  ~RegisteredListener() {
    unregisterEventHandler(fd);
    close(fd);
  }

  int get() const { return fd; }

private:
  int fd;
};

uint32_t boundIPv4Address(int fd) {
  sockaddr_in address = {};
  socklen_t addressSize = sizeof(address);
  if (getsockname(fd, reinterpret_cast<sockaddr *>(&address), &addressSize) !=
      0) {
    throw std::runtime_error("Unable to inspect netREPL listening address");
  }
  if (address.sin_family != AF_INET) {
    throw std::runtime_error("netREPL listener did not use IPv4");
  }
  return ntohl(address.sin_addr.s_addr);
}

// The descriptors of this process that are IPv4 sockets bound to an address
// outside 127.0.0.0/8, listening or not. Looking at our own descriptors,
// rather than connecting to a port to see whether something answers, depends
// on no port number, no other process and no timing. (Whether a socket is
// listening cannot be asked portably: macOS has no SO_ACCEPTCONN to read. A
// socket that was never bound has port 0 and is not counted.)
std::set<int> socketsBoundOffLoopback() {
  std::set<int> r;
  const int n = std::min(getdtablesize(), 65536);
  for (int fd = 0; fd < n; ++fd) {
    sockaddr_in address = {};
    socklen_t addressSize = sizeof(address);
    if (getsockname(fd, reinterpret_cast<sockaddr *>(&address),
                    &addressSize) != 0 ||
        address.sin_family != AF_INET || address.sin_port == 0) {
      continue;
    }
    if ((ntohl(address.sin_addr.s_addr) >> 24) != 127) {
      r.insert(fd);
    }
  }
  return r;
}

// does 'host' have an IPv4 address in 127.0.0.0/8, as this machine resolves it
bool resolvesToIPv4Loopback(const char *host) {
  addrinfo hints = {};
  hints.ai_family = AF_INET;
  hints.ai_socktype = SOCK_STREAM;
  addrinfo *res = nullptr;
  if (getaddrinfo(host, "0", &hints, &res) != 0) {
    return false;
  }
  bool r = false;
  for (const addrinfo *p = res; p != nullptr; p = p->ai_next) {
    if (p->ai_family == AF_INET &&
        (ntohl(reinterpret_cast<const sockaddr_in *>(p->ai_addr)
                   ->sin_addr.s_addr) >> 24) == 127) {
      r = true;
    }
  }
  freeaddrinfo(res);
  return r;
}

// A directory of our own for socket files, removed with whatever is in it
// however the test ends. A socket path has to fit in sockaddr_un (about 100
// bytes), which a long $TMPDIR may not leave room for; /tmp does.
class SocketDir {
public:
  SocketDir() {
    const char *tmp = getenv("TMPDIR");
    std::string base = (tmp != nullptr && tmp[0] != '\0') ? tmp : "/tmp";
    while (base.size() > 1 && base.back() == '/') {
      base.pop_back();
    }
    const std::string name = "/hobbes-netrepl-XXXXXX";
    if (base.size() + name.size() + sizeof("/repl.sock") >
        sizeof(sockaddr_un().sun_path)) {
      base = "/tmp";
    }
    std::string templ = base + name;
    if (mkdtemp(&templ[0]) == nullptr) {
      throw std::runtime_error("Unable to make a directory for socket files: " +
                               std::string(strerror(errno)));
    }
    this->dir = templ;
  }
  ~SocketDir() {
    for (const auto &e : entries()) {
      unlink(file(e).c_str());
    }
    rmdir(this->dir.c_str());
  }
  SocketDir(const SocketDir &) = delete;
  SocketDir &operator=(const SocketDir &) = delete;

  std::string file(const std::string &name) const {
    return this->dir + "/" + name;
  }
  std::vector<std::string> entries() const {
    std::vector<std::string> r;
    if (DIR *d = opendir(this->dir.c_str())) {
      while (const dirent *e = readdir(d)) {
        const std::string n = e->d_name;
        if (n != "." && n != "..") {
          r.push_back(n);
        }
      }
      closedir(d);
    }
    return r;
  }

private:
  std::string dir;
};

// the permission bits of a socket file, or -1 if 'path' is not one
int socketFileMode(const std::string &path) {
  struct stat st;
  if (lstat(path.c_str(), &st) != 0 || !S_ISSOCK(st.st_mode)) {
    return -1;
  }
  return static_cast<int>(st.st_mode & 07777);
}

} // namespace

TEST_UNAUTHENTICATED(Net, netREPLBindsToLoopbackByDefault) {
  NullNetREPLServer server;

  RegisteredListener defaultListener(installNetREPL(0, &server));
  EXPECT_EQ(boundIPv4Address(defaultListener.get()),
            static_cast<uint32_t>(INADDR_LOOPBACK));

  RegisteredListener explicitLoopback(
      installNetREPL("127.0.0.1", 0, &server));
  EXPECT_EQ(boundIPv4Address(explicitLoopback.get()),
            static_cast<uint32_t>(INADDR_LOOPBACK));

  RegisteredListener compilerLoopback(installNetREPL("127.0.0.1", 0, &c()));
  EXPECT_EQ(boundIPv4Address(compilerLoopback.get()),
            static_cast<uint32_t>(INADDR_LOOPBACK));

#if defined(__linux__)
  // All of 127.0.0.0/8 is this host. Linux answers on every address in it;
  // macOS only on 127.0.0.1 unless others are configured, so only Linux can
  // bind one here.
  RegisteredListener otherLoopback(installNetREPL("127.0.0.2", 0, &server));
  EXPECT_EQ(boundIPv4Address(otherLoopback.get()),
            static_cast<uint32_t>(0x7f000002));
#endif
}

// "localhost" is accepted where it names an IPv4 loopback address and refused
// where it does not. Which of those a machine's resolver makes true is not
// this test's business; that the listener agrees with the resolver is.
TEST_UNAUTHENTICATED(Net, unauthenticatedNetREPLOnLocalhostIsALoopbackListener) {
  NullNetREPLServer server;
  const std::set<int> before = socketsBoundOffLoopback();
  int fd = -1;
  try {
    fd = installNetREPL("localhost", 0, &server);
  } catch (std::exception &) {
  }
  if (fd != -1) {
    RegisteredListener listener(fd);
    EXPECT_EQ(boundIPv4Address(fd) >> 24, static_cast<uint32_t>(127));
  } else {
    EXPECT_FALSE(resolvesToIPv4Loopback("localhost"));
  }
  EXPECT_TRUE(socketsBoundOffLoopback() == before);
}

// STRFR-433915: a listener without an authenticator is refused unless its
// address is an IPv4 loopback one, whatever the host text says; one with an
// authenticator may bind any interface.
//
// The refusals are made through the C++ entry points, and a refusal leaves no
// socket bound to the refused address, let alone listening on it.
TEST_UNAUTHENTICATED(Net, refusesAnUnauthenticatedNonLoopbackNetREPL) {
  NullNetREPLServer server;
  const std::set<int> before = socketsBoundOffLoopback();

  // the error names the address that would have been bound, and the host asked for
  EXPECT_EXCEPTION_MSG(installNetREPL("0.0.0.0", 0, &server),
                       std::runtime_error,
                       "installNetREPL: refusing an unauthenticated listener "
                       "on non-loopback address 0.0.0.0 (host '0.0.0.0')");
  EXPECT_TRUE(socketsBoundOffLoopback() == before);

  // no host at all is every interface
  EXPECT_EXCEPTION_MSG(installNetREPL("", 0, &server), std::runtime_error,
                       "non-loopback address 0.0.0.0 (host '')");
  EXPECT_TRUE(socketsBoundOffLoopback() == before);

  // the cc* overloads
  EXPECT_EXCEPTION_MSG(installNetREPL("0.0.0.0", 0, &c()), std::runtime_error,
                       "refusing an unauthenticated listener");
  EXPECT_EXCEPTION_MSG(installNetREPL("", 0, &c()), std::runtime_error,
                       "refusing an unauthenticated listener");
  EXPECT_TRUE(socketsBoundOffLoopback() == before);

  // With a secret the same address is bound. This listener can be reached
  // from other hosts for as long as this block runs; it demands the secret
  // and serves nothing (NullNetREPLServer).
  {
    RegisteredListener authenticated(
        installNetREPL("0.0.0.0", 0, &server,
                       std::string("netrepl-test-shared-secret")));
    EXPECT_EQ(boundIPv4Address(authenticated.get()),
              static_cast<uint32_t>(INADDR_ANY));
    // which also shows that socketsBoundOffLoopback() would see one
    EXPECT_TRUE(socketsBoundOffLoopback().count(authenticated.get()) == 1);
  }
  EXPECT_TRUE(socketsBoundOffLoopback() == before);
}

namespace {
// Runs `body` in a child process and gives back what it returns (-1 if the
// child could not be made, died or hung). requireNetREPLAuthentication() cannot
// be undone, so a test of it must not make the call in the process that runs
// the rest of the suite.
int inAChildThatRequiresAuth(int (*body)()) {
  std::cout.flush();
  std::cerr.flush();
  pid_t pid = fork();
  if (pid == -1) {
    return -1;
  }
  if (pid == 0) {
    int r = 99;
    try {
      r = body();
    } catch (...) {
    }
    _exit(r);
  }
  int ws = 0;
  const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(60);
  for (;;) {
    pid_t w = waitpid(pid, &ws, WNOHANG);
    if (w == pid) break;
    if ((w == -1 && errno != EINTR) || std::chrono::steady_clock::now() >= deadline) {
      kill(pid, SIGKILL);
      while (waitpid(pid, &ws, 0) == -1 && errno == EINTR) { }
      return -1;
    }
    std::this_thread::sleep_for(std::chrono::milliseconds(5));
  }
  return WIFEXITED(ws) ? WEXITSTATUS(ws) : -1;
}

template <typename F>
bool refusedForWantOfAuth(F f, const char* what) {
  try {
    f();
  } catch (std::runtime_error& ex) {
    return strstr(ex.what(), what) != nullptr;
  } catch (...) {
  }
  return false;
}

hobbes::cc* authRequiredCC = nullptr;
std::string authRequiredSocketPath;

// each step that goes wrong has its own exit code, so that a failure says which
int unauthenticatedInstallsWhereAuthIsRequired() {
  const char* msg = "requires an authenticated net REPL listener";
  NullNetREPLServer server;
  const std::string path = authRequiredSocketPath;
  hobbes::cc* cc = authRequiredCC;

#ifndef HOBBES_REQUIRE_NETREPL_AUTH
  if (netREPLRequiresAuthentication()) return 1;
#endif
  requireNetREPLAuthentication();
  if (!netREPLRequiresAuthentication()) return 2;

  // all six, the loopback and owner-only ones included
  if (!refusedForWantOfAuth([&] { installNetREPL(0, &server); }, msg)) return 3;
  if (!refusedForWantOfAuth([&] { installNetREPL("127.0.0.1", 0, &server); }, msg)) return 4;
  if (!refusedForWantOfAuth([&] { installNetREPL(path, &server); }, msg)) return 5;
  if (!refusedForWantOfAuth([&] { installNetREPL(0, cc); }, msg)) return 6;
  if (!refusedForWantOfAuth([&] { installNetREPL("127.0.0.1", 0, cc); }, msg)) return 7;
  if (!refusedForWantOfAuth([&] { installNetREPL(path, cc); }, msg)) return 8;

  // and a refusal made no socket file
  struct stat st;
  if (::lstat(path.c_str(), &st) == 0) return 9;

  // With a secret, or an authenticator, a listener is installed as before.
  // (Not on macOS: a forked child does not inherit the kqueue of the event
  // loop, so nothing can be registered in this process there. The refusals
  // above come before a listener is registered.)
#if !defined(__APPLE__)
  const std::string secret = "netrepl-test-shared-secret";
  if (installNetREPL(0, &server, secret) < 0) return 10;
  if (installNetREPL("127.0.0.1", 0, &server, sharedSecretAuthenticator(secret)) < 0) return 11;
  if (installNetREPL(path, &server, secret) < 0) return 12;
  if (::lstat(path.c_str(), &st) != 0) return 13;
  ::unlink(path.c_str());
#endif
  return 0;
}
}

// A process that requires authentication (a build with
// HOBBES_REQUIRE_NETREPL_AUTH starts that way) has no listener without it,
// not on loopback and not on a socket file of its owner's either.
TEST(Net, refusesEveryUnauthenticatedNetREPLWhereAuthIsRequired) {
  SocketDir dir;
  authRequiredCC = &c();
  authRequiredSocketPath = dir.file("auth-required.sock");
#ifdef HOBBES_REQUIRE_NETREPL_AUTH
  // a build with the option starts that way
  EXPECT_TRUE(netREPLRequiresAuthentication());
  EXPECT_EQ(inAChildThatRequiresAuth(&unauthenticatedInstallsWhereAuthIsRequired), 0);
#else
  EXPECT_TRUE(!netREPLRequiresAuthentication());
  EXPECT_EQ(inAChildThatRequiresAuth(&unauthenticatedInstallsWhereAuthIsRequired), 0);
  // the child's choice was its own
  EXPECT_TRUE(!netREPLRequiresAuthentication());
#endif
}

// The socket file of a listener without an authenticator is for its owner
// only. The mode is read from the file; that the operating system refuses
// another account on the strength of it is not something a test running as
// one account can show.
TEST_UNAUTHENTICATED(Net, unauthenticatedUnixNetREPLIsOwnerOnly) {
  NullNetREPLServer server;
  SocketDir dir;

  const std::string forServer = dir.file("repl.sock");
  {
    RegisteredListener listener(installNetREPL(forServer, &server));
    EXPECT_EQ(socketFileMode(forServer), 0600);
  }

  const std::string forCompiler = dir.file("cc.sock");
  {
    RegisteredListener listener(installNetREPL(forCompiler, &c()));
    EXPECT_EQ(socketFileMode(forCompiler), 0600);
  }

  // A file already there is replaced, not reused with the mode it had.
  EXPECT_EQ(chmod(forServer.c_str(), 0666), 0);
  {
    RegisteredListener listener(installNetREPL(forServer, &server));
    EXPECT_EQ(socketFileMode(forServer), 0600);
  }
}

// A path that does not fit in sockaddr_un used to be bound under a truncated
// name. It is refused before anything is created.
TEST_UNAUTHENTICATED(Net, unauthenticatedUnixNetREPLRefusesAPathItCannotBind) {
  NullNetREPLServer server;
  SocketDir dir;
  const std::string tooLong = dir.file(std::string(200, 'x'));

  EXPECT_EXCEPTION_MSG(installNetREPL(tooLong, &server), std::runtime_error,
                       "the limit is");
  EXPECT_EXCEPTION_MSG(installNetREPL(tooLong, &c()), std::runtime_error,
                       "the limit is");
  EXPECT_TRUE(dir.entries().empty());
}

/**************************
 * types/data for net communication
 **************************/
using NameCounts = std::map<std::string, size_t>;
using NC = std::pair<std::string, size_t>;
bool operator==(const NameCounts &ncs, const std::vector<NC> &ncsc) {
  for (const auto &nc : ncsc) {
    auto i = ncs.find(nc.first);
    if (i == ncs.end() || i->second != nc.second) {
      return false;
    }
  }
  return ncs.size() == ncsc.size();
}

std::ostream &operator<<(std::ostream &os, const NC &nc) {
  os << "(\"" << nc.first << "\", " << nc.second << ")";
  return os;
}
template <typename T>
std::ostream &operator<<(std::ostream &os, const std::vector<T> &xs) {
  os << "[";
  if (!xs.empty()) {
    os << xs[0];
    for (size_t i = 1; i < xs.size(); ++i)
      os << ", " << xs[i];
  }
  os << "]";
  return os;
}
std::ostream &operator<<(std::ostream &os, const NameCounts &ncsc) {
  os << "{";
  auto nc = ncsc.begin();
  if (nc != ncsc.end()) {
    os << "\"" << nc->first << "\" => " << nc->second;
    ++nc;
    for (; nc != ncsc.end(); ++nc)
      os << ", "
         << "\"" << nc->first << "\" => " << nc->second;
  }
  os << "}";
  return os;
}

DEFINE_ENUM(Kid, (Jim), (Bob));

DEFINE_STRUCT(Group, (std::string, id), (Kid, kid), (double, aa), (size_t, bb));
using Groups = std::vector<Group>;
std::ostream &operator<<(std::ostream &os, const Group &g) {
  os << "{id=\"" << g.id
     << "\", kid=" << ((g.kid == Kid::Jim()) ? "|Jim|" : "|Bob|")
     << ", aa=" << g.aa << ", bb=" << g.bb << "}";
  return os;
}

DEFINE_VARIANT(V, (Bob, int), (Frank, std::string), (Nothing, hobbes::unit));

// make sure that enums with custom ctor IDs transfer correctly
enum class CustomIDEnum : uint32_t { Red = 55, Green = 12, Blue = 257 };
std::ostream &operator<<(std::ostream &os, const CustomIDEnum &e) {
  switch (e) {
  case CustomIDEnum::Red:
    os << "|Red|";
    break;
  case CustomIDEnum::Green:
    os << "|Green|";
    break;
  case CustomIDEnum::Blue:
    os << "|Blue|";
    break;
  default:
    os << "???";
    break;
  }
  return os;
}

namespace hobbes {
namespace net {
template <> struct io<CustomIDEnum> {
  static const bool can_memcpy = true;
  static ty::desc type() {
    ty::Variant::Ctors cs;
    cs.push_back(ty::Variant::Ctor(
        "Red", static_cast<uint32_t>(CustomIDEnum::Red), ty::prim("unit")));
    cs.push_back(ty::Variant::Ctor(
        "Green", static_cast<uint32_t>(CustomIDEnum::Green), ty::prim("unit")));
    cs.push_back(ty::Variant::Ctor(
        "Blue", static_cast<uint32_t>(CustomIDEnum::Blue), ty::prim("unit")));
    return ty::variant(cs);
  }
  static void write(const NetREPLSocket& s, const CustomIDEnum &x) {
    io<uint32_t>::write(s, static_cast<uint32_t>(x));
  }
  static void read(const NetREPLSocket& s, CustomIDEnum *x) {
    io<uint32_t>::read(s, reinterpret_cast<uint32_t *>(x));
  }

  using async_read_state = io<uint32_t>::async_read_state;
  static void prepare(async_read_state *o) { io<uint32_t>::prepare(o); }
  static bool accum(const NetREPLSocket& s, async_read_state *o, CustomIDEnum *x) {
    return io<uint32_t>::accum(s, o, reinterpret_cast<uint32_t *>(x));
  }
};
} // namespace net
} // namespace hobbes

using rgb_t = int[3];
DEFINE_STRUCT(RGB, (rgb_t, val));

/**************************
 * the synchronous client networking API
 **************************/
DEFINE_NET_CLIENT(
    SyncClient, (add, int(int, int), "\\x y.x+y"),
    (doit, std::string(), "\\().\"missiles launched\""),
    (misc, NameCounts(std::string, size_t),
     "\\n c.[(n++\"_\"++show(i), i) | i <- [0L..c]]"),
    (grpv, V(Group), "\\_.|Frank=\"frank\"|"),
    (nothing, V(), "\\_.|Nothing=()|"),
    (recover, Groups(int, int),
     "\\i "
     "e.[{id=\"group_\"++show(k),kid=|Jim|,aa=convert(k),bb=convert(k)}|k<-[i.."
     "e]]"),
    (eidv, CustomIDEnum(CustomIDEnum), "id"),
    (inverse, RGB(RGB),
     "\\x.do{saelem(x.val,0L)<-255-saelem(x.val,0L);saelem(x.val,1L)<-255-"
     "saelem(x.val,1L);saelem(x.val,2L)<-255-saelem(x.val,2L); return x}"));

TEST_UNAUTHENTICATED(Net, syncClientAPI) {
  SyncClient c("localhost", testServerPort());
  EXPECT_EQ(c.add(1, 2), 3);
  EXPECT_EQ(c.doit(), "missiles launched");
  EXPECT_EQ(c.misc("foo", 5),
            list(NC("foo_0", 0), NC("foo_1", 1), NC("foo_2", 2), NC("foo_3", 3),
                 NC("foo_4", 4), NC("foo_5", 5)));

  Group grp = {"id", Kid::Jim(), 4.2, 42};
  EXPECT_EQ(grp, grp);
  for (size_t i = 0; i < 10; ++i) {
    EXPECT_EQ(c.grpv(grp), V::Frank("frank"));
  }
  EXPECT_EQ(c.nothing(), V::Nothing(hobbes::unit()));

  Groups ros = {{"group_0", Kid::Jim(), 0.0, 0},
                {"group_1", Kid::Jim(), 1.0, 1},
                {"group_2", Kid::Jim(), 2.0, 2},
                {"group_3", Kid::Jim(), 3.0, 3},
                {"group_4", Kid::Jim(), 4.0, 4}};
  EXPECT_EQ(c.recover(0, 4), ros);

  EXPECT_EQ(c.eidv(CustomIDEnum::Green), CustomIDEnum::Green);

  auto inv = c.inverse(RGB{{0, 255, 0}});
  EXPECT_EQ(std::vector<int>(inv.val, inv.val + 3),
            std::vector<int>({255, 0, 255}));
}

// a raw-socket read in these tests must fail rather than hang the suite if
// the server ever stops answering or dropping the peer
static int withReceiveTimeout(int fd) {
  struct timeval tv;
  tv.tv_sec  = 10;
  tv.tv_usec = 0;
  ::setsockopt(fd, SOL_SOCKET, SO_RCVTIMEO, &tv, sizeof(tv));
  return fd;
}

TEST_UNAUTHENTICATED(Net, rejectedHandshakeLeavesTheServerServing) {
  // a peer that opens with a protocol version the server does not speak is
  // dropped at the handshake. The drop used to fall through to register an
  // event handler on the socket it had just closed; that registration failed,
  // and the failure path closed the socket a second time -- by then possibly
  // some other thread's. The peer should simply see its connection closed,
  // and the next client should be served as usual.
  int fd = withReceiveTimeout(connectSocket("localhost", testServerPort()));
  fdwrite(fd, static_cast<uint32_t>(0xdeadbeef));
  char b = 0;
  EXPECT_EQ(::recv(fd, &b, 1, 0), ssize_t(0)); // orderly EOF: the server hung up
  ::close(fd);

  SyncClient c("localhost", testServerPort());
  EXPECT_EQ(c.add(1, 2), 3);
}

TEST(Net, authenticatedNetREPLRejectsMissingAndWrongSecrets) {
  const int port = testAuthenticatedServerPort();

  int legacy = withReceiveTimeout(connectSocket("localhost", port));
  fdwrite(legacy, static_cast<uint32_t>(0x00010000));
  char b = 0;
  EXPECT_EQ(::recv(legacy, &b, 1, 0), ssize_t(0));
  ::close(legacy);

  // a wrong secret is answered with a rejection byte, then the hang-up
  int wrong = withReceiveTimeout(connectSocket("localhost", port));
  fdwrite(wrong, static_cast<uint32_t>(0x00010001));
  fdwrite(wrong, std::string("wrong-secret"));
  b = 1;
  EXPECT_EQ(::recv(wrong, &b, 1, 0), ssize_t(1));
  EXPECT_EQ(static_cast<int>(b), 0);
  EXPECT_EQ(::recv(wrong, &b, 1, 0), ssize_t(0));
  ::close(wrong);

  int oversized = withReceiveTimeout(connectSocket("localhost", port));
  fdwrite(oversized, static_cast<uint32_t>(0x00010001));
  fdwrite(oversized, static_cast<size_t>(4097));
  EXPECT_EQ(::recv(oversized, &b, 1, 0), ssize_t(0));
  ::close(oversized);

  SyncClient authorized(
      "localhost", static_cast<size_t>(port),
      net::NetREPLSharedSecret(authenticatedServerSecret));
  EXPECT_EQ(authorized.add(20, 22), 42);
}

static std::string testServerHostPort();
static std::string testAuthenticatedServerHostPort();

TEST_UNAUTHENTICATED(Net, authenticatedClientsReportARejectedSecret) {
  // without an answer from the server a wrong secret looked like a working
  // session until the first request hit the closed connection -- an EOF, or a
  // SIGPIPE that could take an embedding process down
  const int port = testAuthenticatedServerPort();
  const std::string hostPort = testAuthenticatedServerHostPort();

  bool syncClientThrew = false;
  try {
    SyncClient wrong("localhost", static_cast<size_t>(port),
                     net::NetREPLSharedSecret("wrong-secret"));
  } catch (std::exception& ex) {
    syncClientThrew = std::string(ex.what()).find("authentication rejected") != std::string::npos;
  }
  EXPECT_TRUE(syncClientThrew);

  bool clientThrew = false;
  try {
    hobbes::Client wrong(hostPort, "wrong-secret");
  } catch (std::exception& ex) {
    clientThrew = std::string(ex.what()).find("authentication rejected") != std::string::npos;
  }
  EXPECT_TRUE(clientThrew);

  // a listener without a secret does not speak the authenticated protocol
  bool legacyThrew = false;
  try {
    hobbes::Client toLegacy(testServerHostPort(), authenticatedServerSecret);
  } catch (std::exception& ex) {
    legacyThrew = std::string(ex.what()).find("authentication rejected") != std::string::npos;
  }
  EXPECT_TRUE(legacyThrew);

  // the right secret is accepted through the same constructor
  hobbes::Client right(hostPort, authenticatedServerSecret);
  EXPECT_EQ(right.remoteHost(), hostPort);

  // and a Connect constraint with a wrong configured secret fails to compile
  hobbes::cc client;
  client.enableRemoteConnections({hostPort});
  client.setRemoteConnectionSharedSecret(hostPort, "wrong-secret");
  EXPECT_EXCEPTION(client.compileFn<void()>(
      "let x = (connection :: (Connect \"" + hostPort + "\" p) => p) in ()"));
}

// A listener that refuses the authenticated handshake (a legacy one sees the
// version word it does not speak) hangs up while the client may still be
// sending the secret. The client wrote the handshake with plain write()s, and
// Linux has no SO_NOSIGPIPE, so a client that lost that race would be killed
// by SIGPIPE rather than see the rejection. Here the peer resets each
// connection as soon as the version word arrives; every attempt must come
// back as an ordinary rejection. (The race was narrow -- the client usually
// finished writing before the peer read -- and the handshake now goes out in
// one send that fits the socket buffer, so this checks how a reset peer is
// reported rather than reproducing the old failure.)
TEST(Net, authenticatedClientReportsAPeerThatResetsDuringTheHandshake) {
  int listener = ::socket(AF_INET, SOCK_STREAM, 0);
  EXPECT_TRUE(listener >= 0);
  sockaddr_in addr = {};
  addr.sin_family = AF_INET;
  addr.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
  addr.sin_port = 0;
  EXPECT_EQ(::bind(listener, reinterpret_cast<sockaddr*>(&addr), sizeof(addr)), 0);
  EXPECT_EQ(::listen(listener, 16), 0);
  socklen_t addrLen = sizeof(addr);
  EXPECT_EQ(::getsockname(listener, reinterpret_cast<sockaddr*>(&addr), &addrLen), 0);
  const std::string hostPort = "127.0.0.1:" + str::from(ntohs(addr.sin_port));

  // accept() waits at most this long for each client, so the peer cannot block
  // forever on one that never connects
  timeval acceptTimeout = {10, 0};
  EXPECT_EQ(::setsockopt(listener, SOL_SOCKET, SO_RCVTIMEO, &acceptTimeout, sizeof(acceptTimeout)), 0);

  const int attempts = 50;
  std::thread peer([listener] {
    for (int i = 0; i < attempts; ++i) {
      int c = ::accept(listener, nullptr, nullptr);
      if (c < 0) {
        if (errno == EINTR) {
          --i;
          continue;
        }
        // anything else, including the listener's receive timeout running out
        // because a client never arrived, ends the peer; closing the listener
        // refuses later clients rather than leaving them waiting on a status
        // byte no one will send
        break;
      }
      uint32_t version = 0;
      ssize_t ignored = ::recv(c, &version, sizeof(version), MSG_WAITALL);
      (void)ignored;
      linger reset = {1, 0}; // close with a reset, as a peer that is gone would
      ::setsockopt(c, SOL_SOCKET, SO_LINGER, &reset, sizeof(reset));
      ::close(c);
    }
    ::close(listener);
  });

  int rejected = 0;
  for (int i = 0; i < attempts; ++i) {
    try {
      hobbes::Client client(hostPort, authenticatedServerSecret);
    } catch (std::exception& ex) {
      if (std::string(ex.what()).find("authentication rejected") != std::string::npos) {
        ++rejected;
      }
    }
  }
  peer.join();
  EXPECT_EQ(rejected, attempts);
}

TEST(Net, authenticatedHandshakeDeliveredOneByteAtATime) {
  const int port = testAuthenticatedServerPort();
  int fd = withReceiveTimeout(connectSocket("localhost", port));

  std::string handshake;
  const uint32_t version = 0x00010001;
  const size_t n = authenticatedServerSecret.size();
  handshake.append(reinterpret_cast<const char*>(&version), sizeof(version));
  handshake.append(reinterpret_cast<const char*>(&n), sizeof(n));
  handshake.append(authenticatedServerSecret);
  for (char ch : handshake) {
    EXPECT_EQ(::send(fd, &ch, 1, 0), ssize_t(1));
    std::this_thread::sleep_for(std::chrono::milliseconds(2));
  }

  char b = 0;
  EXPECT_EQ(::recv(fd, &b, 1, 0), ssize_t(1));
  EXPECT_EQ(static_cast<int>(b), 1);
  ::close(fd);
}

TEST(Net, partialAuthenticatedHandshakeDoesNotStallTheServer) {
  const int port = testAuthenticatedServerPort();
  int stalled = connectSocket("localhost", port);
  fdwrite(stalled, static_cast<uint32_t>(0x00010001));
  fdwrite(stalled, authenticatedServerSecret.size());
  fdwrite(stalled, authenticatedServerSecret.data(), 1);

  SyncClient authorized(
      "localhost", static_cast<size_t>(port),
      net::NetREPLSharedSecret(authenticatedServerSecret));
  EXPECT_EQ(authorized.add(19, 23), 42);
  ::close(stalled);
}

// A listener can authenticate its peers with a handshake the embedding
// application supplies (NetREPLAuthenticator), and a client answers with the
// matching NetREPLClientAuthenticator. The mechanism here is a toy
// challenge-response with the shape of a real one: the client names a user,
// the server sends a challenge, the client answers it with that user's key,
// and the server's acceptance carries a proof of its own for the client to
// check. Two rounds, tokens in both directions, an identity at the end.
namespace {

const std::string testAuthMechanism = "test-challenge";
const std::string testAuthUser      = "alice";
const std::string testAuthKey       = "alice-test-only-key";

// Reversible framing and a sequence check for tests, with no cryptography.
class TestRecordProtector : public net::NetREPLRecordProtector {
public:
  std::string seal(const char* data, size_t size) override {
    std::string token(1, 'R');
    token.append(reinterpret_cast<const char*>(&sent), sizeof(sent));
    ++sent;
    token.append(std::reverse_iterator<const char*>(data + size),
                 std::reverse_iterator<const char*>(data));
    return token;
  }

  std::string open(const char* data, size_t size) override {
    uint32_t seq = 0;
    const size_t header = 1 + sizeof(seq);
    if (size <= header || data[0] != 'R') {
      throw std::runtime_error("Invalid test record");
    }
    std::memcpy(&seq, data + 1, sizeof(seq));
    if (seq != received++) {
      throw std::runtime_error("Invalid test sequence number");
    }
    return std::string(std::reverse_iterator<const char*>(data + size),
                       std::reverse_iterator<const char*>(data + header));
  }

private:
  uint32_t sent = 0;
  uint32_t received = 0;
};

class TestChallengeAuthenticator : public NetREPLAuthenticator {
public:
  explicit TestChallengeAuthenticator(bool protectedRecords = false, bool supplyProtector = true)
    : protectedRecords(protectedRecords), supplyProtector(supplyProtector) {}

  bool protectsRecords() const override { return protectedRecords; }
  std::string mechanism() const override { return testAuthMechanism; }
  size_t maxTokenBytes() const override { return 256; }

  std::unique_ptr<NetREPLAuthSession> newSession(int) override {
    return std::unique_ptr<NetREPLAuthSession>(new Session(++this->sessions, supplyProtector));
  }

private:
  class Session : public NetREPLAuthSession {
  public:
    Session(int n, bool supplyProtector)
      : challenge("challenge-" + str::from(n)), supplyProtector(supplyProtector) {}

    std::unique_ptr<net::NetREPLRecordProtector> releaseRecordProtector() override {
      return proven && supplyProtector ? std::make_unique<TestRecordProtector>() : nullptr;
    }

    Result step(const std::string& token, std::string* reply) override {
      if (this->user.empty()) {
        if (token == "throw") {
          throw std::runtime_error("this session cannot go on");
        }
        if (token != testAuthUser && token != "mallory" && token != "loop") {
          return Result::Reject; // no such user
        }
        this->user = token;
        *reply = this->challenge;
        return Result::Continue;
      }
      if (this->user == "loop") {
        *reply = this->challenge;
        return Result::Continue; // never settles
      }
      const std::string key = this->user == testAuthUser ? testAuthKey : "mallory-test-only-key";
      if (token != this->challenge + ":" + key) {
        return Result::Reject;
      }
      this->proven = true;
      *reply = "server-proof:" + key;
      return Result::Accept;
    }

    std::string peerIdentity() const override {
      return this->proven ? this->user : std::string();
    }

  private:
    std::string challenge;
    std::string user;
    bool        proven = false;
    bool        supplyProtector;
  };

  bool protectedRecords;
  bool supplyProtector;
  int sessions = 0; // only the listener's event loop makes sessions
};

class TestChallengeClient : public net::NetREPLClientAuthenticator {
public:
  TestChallengeClient(const std::string& user, const std::string& key,
                      const std::string& mechanism = testAuthMechanism,
                      bool protectedRecords = false, bool supplyProtector = true)
      : user(user), key(key), mech(mechanism), protectedRecords(protectedRecords),
        supplyProtector(supplyProtector) {}

  bool protectsRecords() const override { return protectedRecords; }

  std::string mechanism() const override { return this->mech; }

  std::unique_ptr<net::NetREPLClientAuthSession> begin() const override {
    return std::unique_ptr<net::NetREPLClientAuthSession>(new Session(*this));
  }

  // how many sessions checked the server's proof and were satisfied
  int serversVerified() const { return this->verified.load(); }

private:
  class Session : public net::NetREPLClientAuthSession {
  public:
    explicit Session(const TestChallengeClient& auth) : auth(auth) {}

    std::string next(const std::string& serverToken) override {
      if (!this->named) {
        this->named = true;
        return this->auth.user;
      }
      return serverToken + ":" + this->auth.key;
    }

    void accepted(const std::string& finalToken) override {
      if (finalToken != "server-proof:" + this->auth.key) {
        throw std::runtime_error("the server did not prove itself");
      }
      ++this->auth.verified;
      verified = true;
    }

    std::unique_ptr<net::NetREPLRecordProtector> releaseRecordProtector() override {
      return verified && auth.supplyProtector ? std::make_unique<TestRecordProtector>() : nullptr;
    }

  private:
    bool verified = false;
    const TestChallengeClient& auth;
    bool named = false;
  };

  std::string user;
  std::string key;
  std::string mech;
  bool protectedRecords;
  bool supplyProtector;
  mutable std::atomic<int> verified{0};
};

// a Server that notes what the listener tells it about each connection, and
// turns one authenticated peer away
class RecordingNetREPLServer : public NullNetREPLServer {
public:
  void authenticated(int, const std::string& mechanism, const std::string& identity) override {
    record("authenticated " + mechanism + " " + identity);
    if (identity == "mallory") {
      throw std::runtime_error("mallory is not welcome here");
    }
  }
  void connect(int) override { record("connect"); }
  void disconnect(int) override { record("disconnect"); }

  // the listener calls in from its own thread, some time after the client has
  // its answer: wait for the calls a test expects
  std::vector<std::string> eventsOnceThereAre(size_t n) {
    std::unique_lock<std::mutex> lk(this->mtx);
    this->changed.wait_for(lk, std::chrono::seconds(10), [&] { return this->events.size() >= n; });
    return this->events;
  }
  void clear() {
    std::lock_guard<std::mutex> lk(this->mtx);
    this->events.clear();
  }

private:
  void record(const std::string& e) {
    {
      std::lock_guard<std::mutex> lk(this->mtx);
      this->events.push_back(e);
    }
    this->changed.notify_all();
  }

  std::mutex               mtx;
  std::condition_variable  changed;
  std::vector<std::string> events;
};

RecordingNetREPLServer& recordingServer() {
  static RecordingNetREPLServer x;
  return x;
}

int customAuthServerPort = -1;    // a cc behind the test mechanism
int protectedAuthServerPort = -1;
int missingProtectorServerPort = -1;
int recordingAuthServerPort = -1; // recordingServer() behind the same mechanism
bool customAuthServerReady = false;
std::mutex customAuthServerMtx;
std::condition_variable customAuthServerStartup;

void runCustomAuthTestServers() {
  std::unique_lock<std::mutex> lk(customAuthServerMtx);
  auto installFrom = [](int port, const std::function<void(int)>& install) {
    for (int end = port + 500; port < end; ++port) {
      try {
        install(port);
        return port;
      } catch (std::exception &) {
      }
    }
    throw std::runtime_error("Couldn't allocate port for custom-auth test server");
  };
  bool installed = false;
  try {
    const int p = installFrom(11501, [](int port) {
      installNetREPL(port, &c(), std::make_shared<TestChallengeAuthenticator>());
    });
    const int r = installFrom(p + 1, [](int port) {
      installNetREPL(port, &recordingServer(), std::make_shared<TestChallengeAuthenticator>());
    });
    const int protectedPort = installFrom(r + 1, [](int port) {
      installNetREPL(port, &c(), std::make_shared<TestChallengeAuthenticator>(true));
    });
    const int missingProtectorPort = installFrom(protectedPort + 1, [](int port) {
      installNetREPL(port, &c(), std::make_shared<TestChallengeAuthenticator>(true, false));
    });
    protectedAuthServerPort = protectedPort;
    missingProtectorServerPort = missingProtectorPort;
    customAuthServerPort    = p;
    recordingAuthServerPort = r;
    installed = true;
  } catch (std::exception &) {
  }
  customAuthServerReady = true;
  lk.unlock();
  customAuthServerStartup.notify_one();
  if (installed) {
    runEventLoop([&]{ return customAuthServerStop.load(); });
  }
}

void startCustomAuthTestServers() {
  if (customAuthServerPort < 0) {
    if (customAuthServerThread.joinable()) {
      customAuthServerThread.join();
    }
    c(); // construct the compiler (and register the exit cleanup) on this thread first
    std::unique_lock<std::mutex> lk(customAuthServerMtx);
    customAuthServerReady = false;
    customAuthServerThread = std::thread(&runCustomAuthTestServers);
    customAuthServerStartup.wait(lk, []{ return customAuthServerReady; });
    if (customAuthServerPort < 0) {
      throw std::runtime_error("Couldn't allocate ports for custom-auth test servers");
    }
  }
}

int testCustomAuthServerPort()    { startCustomAuthTestServers(); return customAuthServerPort; }
int testRecordingAuthServerPort() { startCustomAuthTestServers(); return recordingAuthServerPort; }

// the handshake as it appears on the wire, for peers that speak it by hand
std::string sizedField(const std::string& x) {
  const size_t n = x.size();
  return std::string(reinterpret_cast<const char*>(&n), sizeof(n)) + x;
}
std::string mechanismOpening(const std::string& mechanism) {
  const uint32_t version = 0x00010002;
  return std::string(reinterpret_cast<const char*>(&version), sizeof(version)) + sizedField(mechanism);
}
bool sendRaw(int fd, const std::string& x) {
  return ::send(fd, x.data(), x.size(), 0) == static_cast<ssize_t>(x.size());
}
// the next status byte, or -1 if the server hung up (or said nothing in time)
int recvStatus(int fd) {
  uint8_t b = 0;
  return ::recv(fd, &b, 1, MSG_WAITALL) == 1 ? static_cast<int>(b) : -1;
}
std::string recvSizedField(int fd) {
  size_t n = 0;
  if (::recv(fd, &n, sizeof(n), MSG_WAITALL) != static_cast<ssize_t>(sizeof(n)) || n > 4096) {
    return "<no token>";
  }
  std::string x(n, '\0');
  if (n > 0 && ::recv(fd, &x[0], n, MSG_WAITALL) != static_cast<ssize_t>(n)) {
    return "<short token>";
  }
  return x;
}
int connectForHandshake(int port) {
  int fd = connectSocket("localhost", port);
  struct timeval tv;
  tv.tv_sec  = 10;
  tv.tv_usec = 0;
  ::setsockopt(fd, SOL_SOCKET, SO_RCVTIMEO, &tv, sizeof(tv));
  return fd;
}

// what an attempt to open an authenticated session failed with, or "" if it worked
std::string authFailure(const std::function<void()>& open) {
  try {
    open();
  } catch (std::exception& ex) {
    return ex.what();
  }
  return "";
}
bool contains(const std::string& s, const std::string& part) {
  return s.find(part) != std::string::npos;
}

} // namespace

TEST(Net, customAuthenticatorAcceptsAPeerAndReportsItsIdentity) {
  const int port = testCustomAuthServerPort();
  const TestChallengeClient alice(testAuthUser, testAuthKey);

  // the header-only client, through DEFINE_NET_CLIENT
  SyncClient sync("localhost", static_cast<size_t>(port), alice);
  EXPECT_EQ(sync.add(20, 22), 42);
  sync.reconnect("localhost", static_cast<size_t>(port), alice);
  EXPECT_EQ(sync.add(1, 2), 3);

  // libhobbes' client
  const std::string hostPort = "localhost:" + str::from(port);
  hobbes::Client client(hostPort, alice);
  EXPECT_EQ(client.remoteHost(), hostPort);

  // and a Connect constraint in Hobbes code, with the authenticator
  // registered for its host:port
  hobbes::cc compiler;
  compiler.enableRemoteConnections({hostPort});
  compiler.setRemoteConnectionAuthenticator(
      hostPort, std::make_shared<TestChallengeClient>(testAuthUser, testAuthKey));
  compiler.compileFn<void()>(
      "let x = (connection :: (Connect \"" + hostPort + "\" p) => p) in ()")();

  // every one of alice's sessions was handed the token the server sent with
  // its acceptance, and checked it
  EXPECT_EQ(alice.serversVerified(), 3);

  // the Server is told who authenticated, before it is told of the connection
  recordingServer().clear();
  int fd = connectForHandshake(testRecordingAuthServerPort());
  net::authenticateSession(fd, alice);
  auto events = recordingServer().eventsOnceThereAre(2);
  EXPECT_EQ(events.size(), size_t(2));
  if (events.size() == 2) {
    EXPECT_EQ(events[0], "authenticated " + testAuthMechanism + " " + testAuthUser);
    EXPECT_EQ(events[1], "connect");
  }
  ::close(fd);
  events = recordingServer().eventsOnceThereAre(3);
  EXPECT_EQ(events.size(), size_t(3));
  if (events.size() == 3) {
    EXPECT_EQ(events[2], "disconnect");
  }
}

TEST(Net, customAuthenticatorRejectsAPeer) {
  const int port = testCustomAuthServerPort();
  const std::string hostPort = "localhost:" + str::from(port);
  recordingServer().clear();

  // a wrong answer to the challenge, through each client
  const TestChallengeClient wrongKey(testAuthUser, "not-alices-key");
  std::string why = authFailure([&] { SyncClient x("localhost", static_cast<size_t>(port), wrongKey); });
  EXPECT_TRUE(contains(why, "authentication rejected"));
  EXPECT_TRUE(contains(why, "refused the 'test-challenge' handshake"));

  why = authFailure([&] { hobbes::Client x(hostPort, wrongKey); });
  EXPECT_TRUE(contains(why, "authentication rejected by '" + hostPort + "'"));

  hobbes::cc compiler;
  compiler.enableRemoteConnections({hostPort});
  compiler.setRemoteConnectionAuthenticator(
      hostPort, std::make_shared<TestChallengeClient>(testAuthUser, "not-alices-key"));
  EXPECT_EXCEPTION(compiler.compileFn<void()>(
      "let x = (connection :: (Connect \"" + hostPort + "\" p) => p) in ()"));
  EXPECT_EXCEPTION(compiler.setRemoteConnectionAuthenticator(hostPort, nullptr));

  // a user the server does not know is refused at the first token, and a
  // session that throws refuses its peer
  why = authFailure([&] { hobbes::Client x(hostPort, TestChallengeClient("nobody", testAuthKey)); });
  EXPECT_TRUE(contains(why, "refused the 'test-challenge' handshake"));
  why = authFailure([&] { hobbes::Client x(hostPort, TestChallengeClient("throw", testAuthKey)); });
  EXPECT_TRUE(contains(why, "refused the 'test-challenge' handshake"));

  // a session that never settles is cut off: the listener refuses the peer
  // once it has gone the most rounds a handshake may take
  why = authFailure([&] { hobbes::Client x(hostPort, TestChallengeClient("loop", testAuthKey)); });
  EXPECT_TRUE(contains(why, "authentication rejected"));

  // on the wire: a rejection byte, then the hang-up, and no request is read
  int fd = connectForHandshake(port);
  EXPECT_TRUE(sendRaw(fd, mechanismOpening(testAuthMechanism) + sizedField(testAuthUser)));
  EXPECT_EQ(recvStatus(fd), 2);
  EXPECT_TRUE(contains(recvSizedField(fd), "challenge-"));
  EXPECT_TRUE(sendRaw(fd, sizedField("a guess")));
  EXPECT_EQ(recvStatus(fd), 0);
  EXPECT_EQ(recvStatus(fd), -1);
  ::close(fd);

  // a client whose session is not satisfied with the server's acceptance
  // does not open the session, and what its session threw is what is reported
  why = authFailure([&] {
    class DistrustfulClient : public TestChallengeClient {
    public:
      DistrustfulClient() : TestChallengeClient(testAuthUser, testAuthKey) {}
      std::unique_ptr<net::NetREPLClientAuthSession> begin() const override {
        class Session : public net::NetREPLClientAuthSession {
        public:
          explicit Session(std::unique_ptr<net::NetREPLClientAuthSession> inner) : inner(std::move(inner)) {}
          std::string next(const std::string& t) override { return this->inner->next(t); }
          [[noreturn]] void accepted(const std::string&) override { throw std::runtime_error("the server did not prove itself"); }
        private:
          std::unique_ptr<net::NetREPLClientAuthSession> inner;
        };
        return std::unique_ptr<net::NetREPLClientAuthSession>(new Session(TestChallengeClient::begin()));
      }
    };
    hobbes::Client x(hostPort, DistrustfulClient());
  });
  EXPECT_TRUE(contains(why, "the server did not prove itself"));

  // the Server hears nothing of a peer that did not authenticate ...
  const int recording = testRecordingAuthServerPort();
  fd = connectForHandshake(recording);
  why = authFailure([&] { net::authenticateSession(fd, wrongKey); });
  EXPECT_TRUE(contains(why, "authentication rejected"));
  ::close(fd);

  // ... and can itself turn away one that did: the connection is dropped
  // without Server::connect
  fd = connectForHandshake(recording);
  net::authenticateSession(fd, TestChallengeClient("mallory", "mallory-test-only-key"));
  EXPECT_EQ(recvStatus(fd), -1);
  ::close(fd);

  fd = connectForHandshake(recording);
  net::authenticateSession(fd, TestChallengeClient(testAuthUser, testAuthKey));
  auto events = recordingServer().eventsOnceThereAre(3);
  EXPECT_EQ(events.size(), size_t(3));
  if (events.size() == 3) {
    EXPECT_EQ(events[0], "authenticated " + testAuthMechanism + " mallory");
    EXPECT_EQ(events[1], "authenticated " + testAuthMechanism + " " + testAuthUser);
    EXPECT_EQ(events[2], "connect");
  }
  ::close(fd);

  // an authenticator that cannot be installed is refused outright, rather
  // than leaving a listener that lets everyone in
  NullNetREPLServer server;
  EXPECT_EXCEPTION(installNetREPL(0, &server, std::shared_ptr<NetREPLAuthenticator>()));
  class Unnamed : public TestChallengeAuthenticator {
    std::string mechanism() const override { return ""; }
  };
  EXPECT_EXCEPTION(installNetREPL(0, &server, std::make_shared<Unnamed>()));
  class LongNamed : public TestChallengeAuthenticator {
    std::string mechanism() const override { return std::string(65, 'x'); }
  };
  EXPECT_EXCEPTION(installNetREPL(0, &server, std::make_shared<LongNamed>()));
  class Unbounded : public TestChallengeAuthenticator {
    size_t maxTokenBytes() const override { return static_cast<size_t>(-1); }
  };
  EXPECT_EXCEPTION(installNetREPL(0, &server, std::make_shared<Unbounded>()));
  EXPECT_EXCEPTION(installNetREPL(0, &c(), std::make_shared<Unbounded>()));

  // after all of which the listener still serves a peer that authenticates
  SyncClient ok("localhost", static_cast<size_t>(port), TestChallengeClient(testAuthUser, testAuthKey));
  EXPECT_EQ(ok.add(19, 23), 42);
}

TEST_UNAUTHENTICATED(Net, aPeerStallingInACustomHandshakeDoesNotStallTheServer) {
  // the authenticator never sees the connection: the event loop gathers each
  // token without waiting and calls the session only when a whole one is in,
  // so a peer that stops anywhere in the handshake holds up no one else
  const int port = testCustomAuthServerPort();
  const std::string opening = mechanismOpening(testAuthMechanism);
  const std::string first   = opening + sizedField(testAuthUser);

  // ... part way through the mechanism's name
  int inName = connectForHandshake(port);
  EXPECT_TRUE(sendRaw(inName, first.substr(0, sizeof(uint32_t) + sizeof(size_t) + 3)));

  // ... part way through its first token
  int inToken = connectForHandshake(port);
  EXPECT_TRUE(sendRaw(inToken, first.substr(0, first.size() - 1)));

  // ... having been sent the challenge, and not answering it
  int inChallenge = connectForHandshake(port);
  EXPECT_TRUE(sendRaw(inChallenge, first));
  EXPECT_EQ(recvStatus(inChallenge), 2);
  const std::string challenge = recvSizedField(inChallenge);

  // ... and one that claims a token it will never send, of the largest size
  // the authenticator allows
  int inLargeToken = connectForHandshake(port);
  EXPECT_TRUE(sendRaw(inLargeToken, opening + sizedField(std::string(256, 'x')).substr(0, sizeof(size_t))));

  const TestChallengeClient alice(testAuthUser, testAuthKey);
  {
    SyncClient c("localhost", static_cast<size_t>(port), alice);
    EXPECT_EQ(c.add(1, 2), 3);
  }
  {
    SyncClient c("localhost", testServerPort());
    EXPECT_EQ(c.add(2, 3), 5);
  }

  // the stalled peers were kept, not dropped: each picks up where it stopped
  EXPECT_TRUE(sendRaw(inName, first.substr(sizeof(uint32_t) + sizeof(size_t) + 3)));
  EXPECT_EQ(recvStatus(inName), 2);
  EXPECT_TRUE(sendRaw(inName, sizedField(recvSizedField(inName) + ":" + testAuthKey)));
  EXPECT_EQ(recvStatus(inName), 4);
  EXPECT_EQ(recvSizedField(inName), "server-proof:" + testAuthKey);

  EXPECT_TRUE(sendRaw(inToken, first.substr(first.size() - 1)));
  EXPECT_EQ(recvStatus(inToken), 2);

  EXPECT_TRUE(sendRaw(inChallenge, sizedField(challenge + ":" + testAuthKey)));
  EXPECT_EQ(recvStatus(inChallenge), 4);
  EXPECT_EQ(recvSizedField(inChallenge), "server-proof:" + testAuthKey);

  // a whole handshake delivered a byte at a time comes to the same end
  int slow = connectForHandshake(port);
  auto dribble = [&](const std::string& bytes) {
    for (char ch : bytes) {
      EXPECT_EQ(::send(slow, &ch, 1, 0), ssize_t(1));
      std::this_thread::sleep_for(std::chrono::milliseconds(1));
    }
  };
  dribble(first);
  EXPECT_EQ(recvStatus(slow), 2);
  dribble(sizedField(recvSizedField(slow) + ":" + testAuthKey));
  EXPECT_EQ(recvStatus(slow), 4);

  // a token larger than the authenticator allows is not waited for at all
  int oversized = connectForHandshake(port);
  EXPECT_TRUE(sendRaw(oversized, opening + sizedField(std::string(257, 'x')).substr(0, sizeof(size_t))));
  EXPECT_EQ(recvStatus(oversized), -1);
  int longName = connectForHandshake(port);
  EXPECT_TRUE(sendRaw(longName, mechanismOpening(std::string(65, 'x')).substr(0, sizeof(uint32_t) + sizeof(size_t))));
  EXPECT_EQ(recvStatus(longName), -1);

  for (int fd : {inName, inToken, inChallenge, inLargeToken, slow, oversized, longName}) {
    ::close(fd);
  }

  SyncClient c("localhost", static_cast<size_t>(port), alice);
  EXPECT_EQ(c.add(4, 5), 9);
}

TEST_UNAUTHENTICATED(Net, mismatchedAuthenticatorsAreRefusedOnBothSides) {
  const int customPort = testCustomAuthServerPort();
  const int secretPort = testAuthenticatedServerPort();
  const int legacyPort = testServerPort();
  const TestChallengeClient alice(testAuthUser, testAuthKey);

  // a client with another custom mechanism is told the listener does not use it
  const TestChallengeClient otherMechanism(testAuthUser, testAuthKey, "another-mechanism");
  std::string why = authFailure([&] { SyncClient x("localhost", static_cast<size_t>(customPort), otherMechanism); });
  EXPECT_TRUE(contains(why, "authentication rejected"));
  EXPECT_TRUE(contains(why, "does not use the 'another-mechanism' mechanism"));

  // a shared secret offered to a listener with a custom authenticator
  why = authFailure([&] {
    SyncClient x("localhost", static_cast<size_t>(customPort), net::NetREPLSharedSecret(authenticatedServerSecret));
  });
  EXPECT_TRUE(contains(why, "authentication rejected"));

  // a custom mechanism offered to a listener with a shared secret
  why = authFailure([&] { SyncClient x("localhost", static_cast<size_t>(secretPort), alice); });
  EXPECT_TRUE(contains(why, "authentication rejected"));
  EXPECT_TRUE(contains(why, "may not use this mechanism"));

  // ... and to a listener with no authentication at all
  why = authFailure([&] { SyncClient x("localhost", static_cast<size_t>(legacyPort), alice); });
  EXPECT_TRUE(contains(why, "authentication rejected"));
  why = authFailure([&] { hobbes::Client x("localhost:" + str::from(legacyPort), alice); });
  EXPECT_TRUE(contains(why, "authentication rejected"));

  // a client that does not authenticate is hung up on by a listener that
  // requires it, before anything it sends is read as a request
  int fd = connectForHandshake(customPort);
  fdwrite(fd, static_cast<uint32_t>(0x00010000));
  EXPECT_EQ(recvStatus(fd), -1);
  ::close(fd);
  // a client of the shared secret is not served by the custom mechanism's
  // version word, nor the reverse, whatever it sends next
  // (each opening goes out in one send: the listener hangs up at the version
  // word, and a second write could find the connection already reset)
  const uint32_t sharedSecretVersion = 0x00010001;
  fd = connectForHandshake(customPort);
  EXPECT_TRUE(sendRaw(fd, std::string(reinterpret_cast<const char*>(&sharedSecretVersion), sizeof(sharedSecretVersion)) + sizedField(testAuthUser)));
  EXPECT_EQ(recvStatus(fd), -1);
  ::close(fd);
  fd = connectForHandshake(secretPort);
  EXPECT_TRUE(sendRaw(fd, mechanismOpening(testAuthMechanism) + sizedField(testAuthUser)));
  EXPECT_EQ(recvStatus(fd), -1);
  ::close(fd);

  // no listener was any the worse for it
  {
    SyncClient c("localhost", static_cast<size_t>(customPort), alice);
    EXPECT_EQ(c.add(1, 2), 3);
  }
  {
    SyncClient c("localhost", static_cast<size_t>(secretPort), net::NetREPLSharedSecret(authenticatedServerSecret));
    EXPECT_EQ(c.add(2, 3), 5);
  }
  {
    SyncClient c("localhost", legacyPort);
    EXPECT_EQ(c.add(3, 4), 7);
  }
}

// The shared secret is the built-in authenticator: installing a listener with
// a secret installs sharedSecretAuthenticator(secret), whose one-token session
// is what the existing shared-secret tests above exercise over the wire.
TEST(Net, sharedSecretIsTheBuiltInAuthenticator) {
  EXPECT_EXCEPTION(sharedSecretAuthenticator(""));
  EXPECT_EXCEPTION(sharedSecretAuthenticator(std::string(4097, 'x')));
  auto authenticator = sharedSecretAuthenticator(authenticatedServerSecret);
  EXPECT_EQ(authenticator->mechanism(), std::string("shared-secret"));
  EXPECT_EQ(net::NetREPLSharedSecret(authenticatedServerSecret).mechanism(), std::string("shared-secret"));

  auto session = authenticator->newSession(-1);
  std::string reply;
  EXPECT_TRUE(session->step("wrong-secret", &reply) == NetREPLAuthSession::Result::Reject);
  EXPECT_TRUE(session->step(authenticatedServerSecret + "x", &reply) == NetREPLAuthSession::Result::Reject);
  EXPECT_TRUE(session->step("", &reply) == NetREPLAuthSession::Result::Reject);
  EXPECT_TRUE(session->step(authenticatedServerSecret, &reply) == NetREPLAuthSession::Result::Accept);
  EXPECT_TRUE(reply.empty());
  EXPECT_EQ(session->peerIdentity(), std::string());
}

TEST_UNAUTHENTICATED(Net, syncClientAPIWithConfiguredHostName) {
  SyncClient c("localhost", testServerWithHostPort("localhost"));
  EXPECT_EQ(c.add(1, 2), 3);
  EXPECT_EQ(c.doit(), "missiles launched");
  EXPECT_EQ(c.misc("foo", 5),
            list(NC("foo_0", 0), NC("foo_1", 1), NC("foo_2", 2), NC("foo_3", 3),
                 NC("foo_4", 4), NC("foo_5", 5)));

  Group grp = {"id", Kid::Jim(), 4.2, 42};
  EXPECT_EQ(grp, grp);
  for (size_t i = 0; i < 10; ++i) {
    EXPECT_EQ(c.grpv(grp), V::Frank("frank"));
  }
  EXPECT_EQ(c.nothing(), V::Nothing(hobbes::unit()));

  Groups ros = {{"group_0", Kid::Jim(), 0.0, 0},
                {"group_1", Kid::Jim(), 1.0, 1},
                {"group_2", Kid::Jim(), 2.0, 2},
                {"group_3", Kid::Jim(), 3.0, 3},
                {"group_4", Kid::Jim(), 4.0, 4}};
  EXPECT_EQ(c.recover(0, 4), ros);

  EXPECT_EQ(c.eidv(CustomIDEnum::Green), CustomIDEnum::Green);

  auto inv = c.inverse(RGB{{0, 255, 0}});
  EXPECT_EQ(std::vector<int>(inv.val, inv.val + 3),
            std::vector<int>({255, 0, 255}));
}

TEST_UNAUTHENTICATED(Net, syncClientAPIWithUnConfiguredHostName) {
  SyncClient c("localhost", testServerWithHostPort());
  EXPECT_EQ(c.add(1, 2), 3);
  EXPECT_EQ(c.doit(), "missiles launched");
  EXPECT_EQ(c.misc("foo", 5),
            list(NC("foo_0", 0), NC("foo_1", 1), NC("foo_2", 2), NC("foo_3", 3),
                 NC("foo_4", 4), NC("foo_5", 5)));

  Group grp = {"id", Kid::Jim(), 4.2, 42};
  EXPECT_EQ(grp, grp);
  for (size_t i = 0; i < 10; ++i) {
    EXPECT_EQ(c.grpv(grp), V::Frank("frank"));
  }
  EXPECT_EQ(c.nothing(), V::Nothing(hobbes::unit()));

  Groups ros = {{"group_0", Kid::Jim(), 0.0, 0},
                {"group_1", Kid::Jim(), 1.0, 1},
                {"group_2", Kid::Jim(), 2.0, 2},
                {"group_3", Kid::Jim(), 3.0, 3},
                {"group_4", Kid::Jim(), 4.0, 4}};
  EXPECT_EQ(c.recover(0, 4), ros);

  EXPECT_EQ(c.eidv(CustomIDEnum::Green), CustomIDEnum::Green);

  auto inv = c.inverse(RGB{{0, 255, 0}});
  EXPECT_EQ(std::vector<int>(inv.val, inv.val + 3),
            std::vector<int>({255, 0, 255}));
}
/**************************
 * the asynchronous client networking API
 **************************/
DEFINE_ASYNC_NET_CLIENT(
    AsyncClient, (add, int(int, int), "\\x y.x+y"),
    (doit, std::string(), "\\().\"missiles launched\""),
    (misc, NameCounts(std::string, size_t),
     "\\n c.[(n++\"_\"++show(i), i) | i <- [0L..c]]"),
    (grpv, V(Group), "\\_.|Frank=\"frank\"|"),
    (nothing, V(), "\\().|Nothing=()|"),
    (recover, Groups(int, int),
     "\\i "
     "e.[{id=\"group_\"++show(k),kid=|Jim|,aa=convert(k),bb=convert(k)}|k<-[i.."
     "e]]"),
    (eidv, CustomIDEnum(CustomIDEnum), "id"),
    (inverse, RGB(RGB),
     "\\x.do{saelem(x.val,0L)<-255-saelem(x.val,0L);saelem(x.val,1L)<-255-"
     "saelem(x.val,1L);saelem(x.val,2L)<-255-saelem(x.val,2L); return x}"));
void stepAsyncClient(int, void *p) {
  reinterpret_cast<AsyncClient *>(p)->step();
}

TEST_UNAUTHENTICATED(Net, asyncClientAPI) {
  AsyncClient c("127.0.0.1", "127.0.0.1", testServerPort());
  c.add(1, 2, [](int r) { EXPECT_EQ(r, 3); });
  c.doit([](const std::string &r) { EXPECT_EQ(r, "missiles launched") });
  c.misc("foo", 5, [](const NameCounts &ncs) {
    EXPECT_EQ(ncs, list(NC("foo_0", 0), NC("foo_1", 1), NC("foo_2", 2),
                        NC("foo_3", 3), NC("foo_4", 4), NC("foo_5", 5)));
  });

  Group grp = {"id", Kid::Jim(), 4.2, 42};
  for (size_t i = 0; i < 1000; ++i) {
    c.grpv(grp, [](const V &r) { EXPECT_EQ(r, V::Frank("frank")); });
    c.nothing([](const V &r) { EXPECT_EQ(r, V::Nothing(hobbes::unit())); });
  }

  Groups ros = {{"group_0", Kid::Jim(), 0.0, 0},
                {"group_1", Kid::Jim(), 1.0, 1},
                {"group_2", Kid::Jim(), 2.0, 2},
                {"group_3", Kid::Jim(), 3.0, 3},
                {"group_4", Kid::Jim(), 4.0, 4}};
  c.recover(0, 4, [&](const Groups &r) { EXPECT_EQ(r, ros); });

  c.eidv(CustomIDEnum::Green,
         [](const CustomIDEnum &x) { EXPECT_EQ(x, CustomIDEnum::Green); });

  c.inverse(RGB{{0, 255, 0}}, [](const RGB &inv) {
    EXPECT_EQ(std::vector<int>(inv.val, inv.val + 3),
              std::vector<int>({255, 0, 255}));
  });

  // run a quick epoll loop to process results asynchronously (expect all
  // results within 30 seconds)
  registerEventHandler(c.fd(), &stepAsyncClient, &c);
  for (size_t s = 0; s < 30 && c.pendingRequests() > 0; ++s) {
    runEventLoop(1000 * 1000);
  }
  EXPECT_EQ(c.pendingRequests(), size_t(0));
}

TEST_UNAUTHENTICATED(Net, asyncClientAPIWithConfiguredHostName) {
  AsyncClient c("127.0.0.1", "127.0.0.1", testServerWithHostPort("127.0.0.1"));
  c.add(1, 2, [](int r) { EXPECT_EQ(r, 3); });
  c.doit([](const std::string &r) { EXPECT_EQ(r, "missiles launched") });
  c.misc("foo", 5, [](const NameCounts &ncs) {
    EXPECT_EQ(ncs, list(NC("foo_0", 0), NC("foo_1", 1), NC("foo_2", 2),
                        NC("foo_3", 3), NC("foo_4", 4), NC("foo_5", 5)));
  });

  Group grp = {"id", Kid::Jim(), 4.2, 42};
  for (size_t i = 0; i < 1000; ++i) {
    c.grpv(grp, [](const V &r) { EXPECT_EQ(r, V::Frank("frank")); });
    c.nothing([](const V &r) { EXPECT_EQ(r, V::Nothing(hobbes::unit())); });
  }

  Groups ros = {{"group_0", Kid::Jim(), 0.0, 0},
                {"group_1", Kid::Jim(), 1.0, 1},
                {"group_2", Kid::Jim(), 2.0, 2},
                {"group_3", Kid::Jim(), 3.0, 3},
                {"group_4", Kid::Jim(), 4.0, 4}};
  c.recover(0, 4, [&](const Groups &r) { EXPECT_EQ(r, ros); });

  c.eidv(CustomIDEnum::Green,
         [](const CustomIDEnum &x) { EXPECT_EQ(x, CustomIDEnum::Green); });

  c.inverse(RGB{{0, 255, 0}}, [](const RGB &inv) {
    EXPECT_EQ(std::vector<int>(inv.val, inv.val + 3),
              std::vector<int>({255, 0, 255}));
  });

  // run a quick epoll loop to process results asynchronously (expect all
  // results within 30 seconds)
  registerEventHandler(c.fd(), &stepAsyncClient, &c);
  for (size_t s = 0; s < 30 && c.pendingRequests() > 0; ++s) {
    runEventLoop(1000 * 1000);
  }
  EXPECT_EQ(c.pendingRequests(), size_t(0));
}

TEST_UNAUTHENTICATED(Net, asyncClientAPIWithUnConfiguredHostName) {
  AsyncClient c("127.0.0.1", "127.0.0.1", testServerWithHostPort());
  c.add(1, 2, [](int r) { EXPECT_EQ(r, 3); });
  c.doit([](const std::string &r) { EXPECT_EQ(r, "missiles launched") });
  c.misc("foo", 5, [](const NameCounts &ncs) {
    EXPECT_EQ(ncs, list(NC("foo_0", 0), NC("foo_1", 1), NC("foo_2", 2),
                        NC("foo_3", 3), NC("foo_4", 4), NC("foo_5", 5)));
  });

  Group grp = {"id", Kid::Jim(), 4.2, 42};
  for (size_t i = 0; i < 1000; ++i) {
    c.grpv(grp, [](const V &r) { EXPECT_EQ(r, V::Frank("frank")); });
    c.nothing([](const V &r) { EXPECT_EQ(r, V::Nothing(hobbes::unit())); });
  }

  Groups ros = {{"group_0", Kid::Jim(), 0.0, 0},
                {"group_1", Kid::Jim(), 1.0, 1},
                {"group_2", Kid::Jim(), 2.0, 2},
                {"group_3", Kid::Jim(), 3.0, 3},
                {"group_4", Kid::Jim(), 4.0, 4}};
  c.recover(0, 4, [&](const Groups &r) { EXPECT_EQ(r, ros); });

  c.eidv(CustomIDEnum::Green,
         [](const CustomIDEnum &x) { EXPECT_EQ(x, CustomIDEnum::Green); });

  c.inverse(RGB{{0, 255, 0}}, [](const RGB &inv) {
    EXPECT_EQ(std::vector<int>(inv.val, inv.val + 3),
              std::vector<int>({255, 0, 255}));
  });

  // run a quick epoll loop to process results asynchronously (expect all
  // results within 30 seconds)
  registerEventHandler(c.fd(), &stepAsyncClient, &c);
  for (size_t s = 0; s < 30 && c.pendingRequests() > 0; ++s) {
    runEventLoop(1000 * 1000);
  }
  EXPECT_EQ(c.pendingRequests(), size_t(0));
}

namespace {
// a pipe whose reads cannot block, so a handler run on the wrong descriptor
// fails its read instead of hanging the suite
int nbpipe(int p[2]) {
  if (pipe(p) != 0) return -1;
  for (int fd : {p[0], p[1]}) {
    if (fcntl(fd, F_SETFL, fcntl(fd, F_GETFL) | O_NONBLOCK) != 0) return -1;
  }
  return 0;
}
}

TEST(Net, eventHandlerRegistrationTracksTheDescriptor) {
  // a descriptor the kernel refuses must not leave a handler registered under
  // its number, so unregistering that number afterwards has nothing to do
  runEventLoop(1000); // so the poll set exists, and does not take the number below
  int p[2];
  EXPECT_EQ(nbpipe(p), 0);
  close(p[0]);
  close(p[1]);
  int dead = p[0];
  EXPECT_EXCEPTION(registerEventHandler(dead, [](int) {}));
  unregisterEventHandler(dead);
  unregisterEventHandler(dead);

  // when the number comes back into use, the handler registered for the new
  // descriptor is the one that runs
  EXPECT_EQ(nbpipe(p), 0);
  std::atomic<int> fired{0};
  registerEventHandler(p[0], [&fired](int fd) {
    char b;
    if (read(fd, &b, 1) == 1) {
      ++fired;
    }
  });
  EXPECT_EQ(write(p[1], "x", 1), ssize_t(1));
  for (size_t s = 0; s < 30 && fired == 0; ++s) {
    runEventLoop(100 * 1000);
  }
  EXPECT_EQ(fired.load(), 1);

  // unregistering removes the handler outright, so doing it again is harmless
  // (this used to delete the same closure twice)
  unregisterEventHandler(p[0]);
  unregisterEventHandler(p[0]);
  close(p[0]);
  close(p[1]);
}

namespace {
// two pipes, each with a byte waiting, so that both handlers are delivered in
// one batch; whichever runs first does 'retire' to the other's pipe. The
// second handler of the batch must then not run: its closure has been retired
// (and freed, before this was fixed -- the loop called through freed memory)
void retireTheOtherMidBatch(const std::function<void(int* other)>& retire, std::atomic<int>* replacementRan) {
  int a[2], b[2];
  EXPECT_EQ(nbpipe(a), 0);
  EXPECT_EQ(nbpipe(b), 0);
  int* pipes[2] = {a, b};

  std::atomic<int> ran{0};
  int first = -1;
  auto handler = [&](int me) {
    char c;
    EXPECT_EQ(read(me, &c, 1), ssize_t(1));
    first = me;
    ++ran;
    retire((me == a[0]) ? b : a);
  };
  for (int* p : pipes) {
    registerEventHandler(p[0], handler);
    EXPECT_EQ(write(p[1], "x", 1), ssize_t(1));
  }

  for (size_t s = 0; s < 30 && (ran == 0 || (replacementRan != nullptr && *replacementRan == 0)); ++s) {
    runEventLoop(100 * 1000);
  }
  EXPECT_EQ(ran.load(), 1);

  int* survivor = (first == a[0]) ? a : b;
  unregisterEventHandler(survivor[0]);
  close(survivor[0]);
  close(survivor[1]);
}
}

TEST(Net, handlersRetiredMidBatchAreNotDispatched) {
  // a handler unregisters the other descriptor of its batch
  retireTheOtherMidBatch([](int* other) {
    unregisterEventHandler(other[0]);
    close(other[0]);
    close(other[1]);
  }, nullptr);

  // a handler replaces the other descriptor of its batch with a fresh one
  // under the same number (the old one is closed without being unregistered)
  // and registers that: the stale closure under the number is retired, and it
  // is the new handler that runs, on the next batch
  std::atomic<int> replacementRan{0};
  int replacement[2] = {-1, -1};
  retireTheOtherMidBatch([&](int* other) {
    EXPECT_EQ(nbpipe(replacement), 0);
    EXPECT_EQ(dup2(replacement[0], other[0]), other[0]); // closes the other's, and takes its number whatever else is open
    close(replacement[0]);
    replacement[0] = other[0];
    close(other[1]);
    registerEventHandler(replacement[0], [&replacementRan](int fd) {
      char d;
      if (read(fd, &d, 1) == 1) {
        ++replacementRan;
      }
    });
    EXPECT_EQ(write(replacement[1], "y", 1), ssize_t(1));
  }, &replacementRan);
  EXPECT_EQ(replacementRan.load(), 1);
  unregisterEventHandler(replacement[0]);
  close(replacement[0]);
  close(replacement[1]);
}

TEST(Net, staleInterestFromADuplicatedDescriptorIsNotDispatched) {
  // a registered descriptor is closed (not unregistered) while a duplicate of
  // it stays open, so the kernel keeps its interest, and its number is reused
  // for another descriptor that is then registered: the old interest still
  // delivers the old closure (which the loop used to have freed by then)
  int p[2];
  EXPECT_EQ(nbpipe(p), 0);
  std::atomic<int> staleRan{0};
  registerEventHandler(p[0], [&staleRan](int fd) {
    char b;
    if (read(fd, &b, 1) == 1) {
      ++staleRan;
    }
  });
  int dup0 = dup(p[0]);
  EXPECT_TRUE(dup0 >= 0);

  int q[2];
  EXPECT_EQ(nbpipe(q), 0);
  EXPECT_EQ(dup2(q[0], p[0]), p[0]); // p[0] is now the number of q's read end
  close(q[0]);
  std::atomic<int> freshRan{0};
  registerEventHandler(p[0], [&freshRan](int fd) {
    char b;
    if (read(fd, &b, 1) == 1) {
      ++freshRan;
    }
  });

  // a byte on the old pipe is reported through the old interest
  EXPECT_EQ(write(p[1], "x", 1), ssize_t(1));
  for (size_t s = 0; s < 3; ++s) {
    runEventLoop(100 * 1000);
  }
  EXPECT_EQ(staleRan.load(), 0);
  EXPECT_EQ(freshRan.load(), 0);

  // and one on the new pipe reaches its handler
  EXPECT_EQ(write(q[1], "y", 1), ssize_t(1));
  for (size_t s = 0; s < 30 && freshRan == 0; ++s) {
    runEventLoop(100 * 1000);
  }
  EXPECT_EQ(freshRan.load(), 1);

  unregisterEventHandler(p[0]);
  close(p[0]);
  close(p[1]);
  close(q[1]);
  close(dup0);

  // the same when the number is unregistered after it was closed: the delete
  // has nothing to remove, the interest is still live through the duplicate
  EXPECT_EQ(nbpipe(p), 0);
  std::atomic<int> lateRan{0};
  registerEventHandler(p[0], [&lateRan](int fd) {
    char b;
    if (read(fd, &b, 1) == 1) {
      ++lateRan;
    }
  });
  dup0 = dup(p[0]);
  close(p[0]);
  unregisterEventHandler(p[0]);
  EXPECT_EQ(write(p[1], "x", 1), ssize_t(1));
  for (size_t s = 0; s < 3; ++s) {
    runEventLoop(100 * 1000);
  }
  EXPECT_EQ(lateRan.load(), 0);
  close(p[1]);
  close(dup0);
}

TEST(Net, aHandlerMayReplaceItsOwnRegistration) {
  // a handler replaces its own descriptor with another under the same number
  // and registers that: the closure it is running from is the one displaced,
  // and its captures must outlive the handler (they were released under it once)
  int p[2];
  EXPECT_EQ(nbpipe(p), 0);
  std::atomic<int> ran{0};
  std::atomic<int> newRan{0};
  int q[2] = {-1, -1};
  registerEventHandler(p[0], [&, p](int fd) {
    char b;
    EXPECT_EQ(read(fd, &b, 1), ssize_t(1));
    EXPECT_EQ(nbpipe(q), 0);
    EXPECT_EQ(dup2(q[0], p[0]), p[0]); // closes this handler's descriptor and reuses its number
    close(q[0]);
    q[0] = p[0];
    registerEventHandler(q[0], [&newRan](int nfd) {
      char c;
      if (read(nfd, &c, 1) == 1) {
        ++newRan;
      }
    });
    ++ran; // a capture, after this closure was displaced
  });
  EXPECT_EQ(write(p[1], "x", 1), ssize_t(1));
  for (size_t s = 0; s < 30 && ran == 0; ++s) {
    runEventLoop(100 * 1000);
  }
  EXPECT_EQ(ran.load(), 1);

  EXPECT_EQ(write(q[1], "y", 1), ssize_t(1));
  for (size_t s = 0; s < 30 && newRan == 0; ++s) {
    runEventLoop(100 * 1000);
  }
  EXPECT_EQ(newRan.load(), 1);
  unregisterEventHandler(q[0]);
  close(q[0]);
  close(q[1]);
  close(p[1]);
}

namespace {
template <typename EventLoopFn, typename ExpectPred>
void eventLoopShutdownWithStopFImpl(EventLoopFn elFn, ExpectPred expectPred) {
  struct {
    std::atomic_bool flag{false};
  } stopper;
  std::function<bool()> f = [&stopper]() -> bool { return stopper.flag; };

  using namespace std::chrono_literals;
  using Clock = std::chrono::steady_clock;

  auto t = std::thread([&stopper] {
    std::this_thread::sleep_for(2s);
    stopper.flag = true;
  });

  long long millisecs = 0;
  try {
    const auto startTime = Clock::now();
    elFn(f);
    const auto endTime = Clock::now();
    millisecs =
        std::chrono::duration_cast<std::chrono::milliseconds>(endTime - startTime)
            .count();
  } catch (...) {
    stopper.flag = true;
    t.join();
    throw;
  }
  t.join();
  EXPECT_TRUE(expectPred(millisecs));
}
} // namespace

TEST(Net, eventLoopShutdownWithStopF) {
  // eventLoopShutdownWithStopFImpl sets up a stopFn that returns true after 2000 ms

  // a repeatable timer triggering every 700ms is added to check stopFn periodically,
  // so the loop notices the flag on the first tick after 2000ms plus scheduling
  // overhead; macOS CI runners consistently land around ~2600ms, hence the 3000ms
  // upper bound (do not tighten it back to 2500ms)
  eventLoopShutdownWithStopFImpl(
      [](const std::function<bool()> &stopFn) {
        hobbes::addTimer([] { return true; }, 700);
        hobbes::runEventLoop(stopFn);
      },
      [](auto millisecs) { return millisecs > 1'500 && millisecs < 3'000; });

  // a timeout at 500ms is set for this "one shot" event loop
  // event loop should stop after ~500 ms
  eventLoopShutdownWithStopFImpl(
      [](const std::function<bool()> &stopFn) {
        hobbes::runEventLoop(500'000, stopFn);
      },
      [](auto millisecs) { return millisecs < 1'000; });
}

// Timers that are due run on every step of the event loop. On Linux they ran
// only on a step whose wait timed out with nothing ready, so one descriptor
// that was ready within every wait -- a peer sending a byte at a time -- held
// every timer of that thread off for as long as it went on.
TEST(Net, timersRunWhileADescriptorStaysReady) {
  int p[2] = {-1, -1};
  EXPECT_EQ(nbpipe(p), 0);

  // a descriptor that is always ready: its handler reads a byte and writes
  // another
  std::atomic<size_t> handled{0};
  registerEventHandler(p[0], [&](int fd) {
    char b = 0;
    if (::read(fd, &b, 1) == 1) {
      ++handled;
      if (::write(p[1], "x", 1) != 1) { /* (then it is no longer ready, and the timer runs anyway) */ }
    }
  });
  const ssize_t primed = ::write(p[1], "x", 1);

  // (static: where a timer cannot be taken back it may fire again, after
  // this test has returned)
  static std::atomic<bool> fired{false};
  fired = false;
  addTimer([] { fired = true; return false; }, 20);

  const auto giveUp = std::chrono::steady_clock::now() + std::chrono::seconds(5);
  runEventLoop([&] { return fired.load() || std::chrono::steady_clock::now() > giveUp; });

  unregisterEventHandler(p[0]);
  close(p[0]);
  close(p[1]);

  EXPECT_EQ(primed, ssize_t(1));
  EXPECT_TRUE(fired.load());
  EXPECT_TRUE(handled.load() > 0);
}

#if defined(__linux__)
// Urgent data alone does not run a handler: none reads it, so a socket with
// urgent data pending and nothing else to read was reported on every wait and
// its handler called each time with nothing to read.
TEST(Net, urgentDataAloneDoesNotRunAHandler) {
  int listener = ::socket(AF_INET, SOCK_STREAM, 0);
  EXPECT_TRUE(listener >= 0);
  sockaddr_in addr;
  memset(&addr, 0, sizeof(addr));
  addr.sin_family      = AF_INET;
  addr.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
  addr.sin_port        = 0;
  EXPECT_EQ(::bind(listener, reinterpret_cast<sockaddr*>(&addr), sizeof(addr)), 0);
  EXPECT_EQ(::listen(listener, 1), 0);
  socklen_t len = sizeof(addr);
  EXPECT_EQ(::getsockname(listener, reinterpret_cast<sockaddr*>(&addr), &len), 0);

  int peer = ::socket(AF_INET, SOCK_STREAM, 0);
  EXPECT_TRUE(peer >= 0);
  EXPECT_EQ(::connect(peer, reinterpret_cast<sockaddr*>(&addr), sizeof(addr)), 0);
  int conn = ::accept(listener, nullptr, nullptr);
  EXPECT_TRUE(conn >= 0);
  ::close(listener);
  EXPECT_EQ(::fcntl(conn, F_SETFL, ::fcntl(conn, F_GETFL) | O_NONBLOCK), 0);

  std::atomic<size_t> calls{0};
  std::string got;
  registerEventHandler(conn, [&](int fd) {
    ++calls;
    char b = 0;
    if (::recv(fd, &b, 1, 0) == 1) { got += b; }
  });

  // (what happened is noted, and judged once the handler is gone: a failed
  // expectation leaves this function, and the handler refers to its locals)
  const ssize_t sentUrgent = ::send(peer, "!", 1, MSG_OOB);
  runEventLoop(200 * 1000);
  const size_t callsForUrgentData = calls.load();

  const ssize_t sentOrdinary = ::send(peer, "x", 1, 0);
  for (size_t i = 0; i < 30 && calls == callsForUrgentData; ++i) {
    runEventLoop(100 * 1000);
  }
  unregisterEventHandler(conn);
  ::close(conn);
  ::close(peer);

  EXPECT_EQ(sentUrgent, ssize_t(1));
  EXPECT_EQ(callsForUrgentData, static_cast<size_t>(0));
  EXPECT_EQ(sentOrdinary, ssize_t(1));
  EXPECT_EQ(calls.load(), static_cast<size_t>(1));
  EXPECT_EQ(got, "x");
}
#endif

TEST(Net, clientReadBridgesAreNotUserNameable) {
  // the raw-pointer Client bridges are for generated code only, so their
  // plain names must not resolve in a user expression
  EXPECT_EXCEPTION_MSG(c().compileFn<void()>("unsafeClientRead(1L, 0L)"),
                       std::exception, "Undefined variable");
  EXPECT_EXCEPTION_MSG(
      c().compileFn<void()>("unsafeAppendClientReadFn(1L, 0L)"), std::exception,
      "Undefined variable");
}

TEST(Net, clientReadBridgesRejectForgedHandles) {
  // a handle that names no live connection must be rejected rather than
  // reinterpret_cast and dereferenced (the set lookup never loads from it)
  const auto forged = static_cast<size_t>(0x1234);
  EXPECT_EXCEPTION(Client::unsafeRead(forged, 0));
  EXPECT_EXCEPTION(Client::unsafeAppendReadFn(forged, nullptr));
  EXPECT_EXCEPTION(Client::unsafeRequireUsable(forged));
}

TEST(Net, clientReadBridgesAreDeniedInSafeMode) {
  // the dot-prefixed names cannot be parsed from source text, but a
  // serialized AST can still carry a Var naming one of them, so Safe mode
  // must reject them too
  auto la = LexicalAnnotation::null();
  for (const auto &n :
       {".unsafeClientRead", ".unsafeAppendClientReadFn",
        ".unsafeRequireUsableClient", ".printConnection"}) {
    EXPECT_EXCEPTION(
        translateExprWithOpts(str::strings("Safe"), var(n, la)));
  }

  // a name that is not a raw-pointer bridge still passes the Safe rewrite
  EXPECT_TRUE(translateExprWithOpts(str::strings("Safe"),
                                    var("remoteHost", la)) != nullptr);
}

TEST_UNAUTHENTICATED(Net, connectSocketReportsAResolutionFailure) {
  // a host that does not resolve used to hand a null hostent straight to
  // '*(in_addr*)host->h_addr_list[0]', which faulted the process. Every
  // dotted-quad took that same path, because the digit case called
  // gethostbyaddr with the address as text where it expects four bytes, so
  // it never matched and returned null too. Resolution failure must be an
  // error the caller can catch.
  //
  // ".invalid" is reserved for exactly this (RFC 2606): it never resolves.
  EXPECT_EXCEPTION(connectSocket("nosuchhost.invalid", 1));

  // a dotted-quad resolves and connects like any other spelling of the host
  int fd = connectSocket("127.0.0.1", testServerPort());
  EXPECT_TRUE(fd >= 0);
  ::close(fd);
}

TEST(Net, aForgedConnectionHandleIsNotDereferenced) {
  // the handle in a 'connection N' type is the number N, and an expression
  // can write any number there -- nothing about the type says it came from
  // makeConnection. Uses that dereference it ran while the expression was
  // compiled, so this faulted the process during a net REPL 'prepare' or a
  // ':t', before any decision to evaluate it.
  cc c;
  EXPECT_EXCEPTION(c.compileFn<int()>("let f = (\\x.remoteHost(x::((connection 1094795585)))) in 1"));
  EXPECT_EXCEPTION(c.compileFn<int()>("let f = (\\x.printConnection(x::((connection 1094795585)))) in 1"));

  // and the compiler is still usable afterwards
  EXPECT_EQ(c.compileFn<int()>("1+1")(), 2);
}

TEST(Net, aVariantTagFromTheWireIsChecked) {
  // a variant's tag selects which function handles its payload, out of a
  // table with one entry per constructor. The tag in a reply is whatever the
  // peer sent, and it was used to index that table directly, so a tag past
  // the end read a function pointer from beyond the table and called it.
  using V = variant<int, double>;

  int fds[2] = {-1, -1};
  EXPECT_TRUE(::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);

  // a tag naming no constructor of this variant, with a payload behind it
  fdwrite(fds[1], static_cast<uint32_t>(7));
  fdwrite(fds[1], static_cast<int>(42));

  V got;
  EXPECT_EXCEPTION(net::io<V>::read(fds[0], &got));
  ::close(fds[0]);
  ::close(fds[1]);

  // ... while a tag that does name one still reads (on its own pair: a
  // rejected tag leaves the payload behind it unread, so that stream is done)
  EXPECT_TRUE(::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
  fdwrite(fds[1], static_cast<uint32_t>(0));
  fdwrite(fds[1], static_cast<int>(7));
  net::io<V>::read(fds[0], &got);
  EXPECT_EQ(got.unsafeTag(), uint32_t(0));
  ::close(fds[0]);
  ::close(fds[1]);
}

// a variant payload that counts its live instances, so that a test can tell
// (without a sanitizer) when a payload is destroyed that was never
// constructed, or constructed and never destroyed
struct CountedPayload {
  static int live;
  int value;

  CountedPayload() : value(0) { ++live; }
  explicit CountedPayload(int v) : value(v) { ++live; }
  CountedPayload(const CountedPayload& rhs) : value(rhs.value) { ++live; }
  CountedPayload& operator=(const CountedPayload&) = default;
  ~CountedPayload() { --live; }
};
int CountedPayload::live = 0;

namespace hobbes { namespace net {
template <>
  struct io<CountedPayload> {
    static const bool can_memcpy = false;
    static ty::desc type() { return io<int>::type(); }
    static void write(int s, const CountedPayload& x) { io<int>::write(s, x.value); }
    static void read(int s, CountedPayload* x) { io<int>::read(s, &x->value); }

    using async_read_state = io<int>::async_read_state;
    static void prepare(async_read_state* o) { io<int>::prepare(o); }
    static bool accum(int s, async_read_state* o, CountedPayload* x) { return io<int>::accum(s, o, &x->value); }
  };
}}

DEFINE_VARIANT(WireNumOrText,
  (num,  int),
  (text, std::string)
);

// read one value the way DEFINE_NET_CLIENT does (blocking), or the way
// DEFINE_ASYNC_NET_CLIENT does (in steps, as bytes arrive)
template <typename V>
static void readReply(bool async, int s, V* v) {
  if (async) {
    typename net::io<V>::async_read_state st;
    net::io<V>::prepare(&st);
    while (!net::io<V>::accum(s, &st, v)) { }
  } else {
    net::io<V>::read(s, v);
  }
}

template <typename V>
static void readReplyFrom(bool async, const std::string& reply, V* v) {
  int fds[2] = {-1, -1};
  EXPECT_TRUE(::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
  fdwrite(fds[1], reply.data(), reply.size());
  ::close(fds[1]);
  try {
    readReply(async, fds[0], v);
  } catch (...) {
    ::close(fds[0]);
    throw;
  }
  ::close(fds[0]);
}

// the n bytes that memory holds for bools, without loading any as a bool
static std::string bytesAt(const void* p, size_t n) {
  return std::string(static_cast<const char*>(p), n);
}

using WireFlags = bool[2];
DEFINE_STRUCT(WireFlagged, (bool, flag), (WireFlags, flags));
DEFINE_TYPE_ALIAS(WireFlag, bool);
DEFINE_PACKED_ENUM(WireBoolEnum, bool, (Only));

TEST(Net, aBoolInAReplyIsStoredAsItsLowBit) {
  // the byte a server sent for a bool used to be received directly into it,
  // and compiled code may use a bool as an index
  const std::string sent("\x05\xfe", 2);
  const std::string kept("\x01\x00", 2);
  const std::string two("\x02\0\0\0\0\0\0\0", 8);

  for (bool async : {false, true}) {
    for (int b = 0; b < 256; ++b) {
      bool got = false;
      readReplyFrom(async, std::string(1, static_cast<char>(b)), &got);
      EXPECT_TRUE(bytesAt(&got, 1) == std::string(1, static_cast<char>(b & 1)));
    }

    WireFlagged r{};
    readReplyFrom(async, "\x03" + sent, &r);
    EXPECT_TRUE(bytesAt(&r.flag, 1) == "\x01" && bytesAt(r.flags, 2) == kept);

    WireFlag aliases[2];
    readReplyFrom(async, sent, &aliases);
    EXPECT_TRUE(bytesAt(aliases, 2) == kept);

    std::vector<WireFlag> aliasv;
    readReplyFrom(async, two + sent, &aliasv);
    EXPECT_TRUE(aliasv.size() == 2 && bytesAt(aliasv.data(), 2) == kept);

    WireBoolEnum e;
    readReplyFrom(async, sent, &e);
    EXPECT_TRUE(bytesAt(&e, 1) == "\x01");

    std::vector<WireBoolEnum> enumv;
    readReplyFrom(async, two + sent, &enumv);
    EXPECT_TRUE(enumv.size() == 2 && bytesAt(enumv.data(), 2) == kept);

    // an array longer than one receive, complete and then ending early
    bool many[3000] = {};
    readReplyFrom(async, std::string(3000, '\xff'), &many);
    EXPECT_TRUE(bytesAt(many, 3000) == std::string(3000, '\x01'));
    EXPECT_EXCEPTION(readReplyFrom(async, std::string(2500, '\x03'), &many));
    EXPECT_TRUE(bytesAt(many, 3000) == std::string(3000, '\x01'));
  }
}

TEST(Net, anArrayOfBoolsThatHasArrivedIsReadInOneStep) {
  using Bools = bool[3000];
  int fds[2] = {-1, -1};
  EXPECT_TRUE(::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
  net::setBlockingBit(fds[0], false);

  Bools got = {};
  net::io<Bools>::async_read_state st;
  net::io<Bools>::prepare(&st);
  EXPECT_FALSE(net::io<Bools>::accum(fds[0], &st, &got));

  const std::string reply(3000, '\x07');
  fdwrite(fds[1], reply.data(), 1024);
  EXPECT_FALSE(net::io<Bools>::accum(fds[0], &st, &got));
  fdwrite(fds[1], reply.data(), reply.size() - 1024);
  EXPECT_TRUE(net::io<Bools>::accum(fds[0], &st, &got));
  EXPECT_TRUE(bytesAt(got, 3000) == std::string(3000, '\x01'));

  ::close(fds[0]);
  ::close(fds[1]);
}

// a bool on the wire, but something else in memory
struct WireSwitch {
  int setting = 0;
};

namespace hobbes { namespace net {
template <>
  struct io<WireSwitch> : io<bool> {
    static void write(int s, const WireSwitch& x) { io<bool>::write(s, x.setting > 0); }
    static void read(int s, WireSwitch* x) { bool on = false; io<bool>::read(s, &on); x->setting = on ? 1 : -1; }
    static bool accum(int s, async_read_state* o, WireSwitch* x) {
      bool on = false;
      const bool done = io<bool>::accum(s, o, &on);
      x->setting = on ? 1 : -1;
      return done;
    }
  };
}}

TEST(Net, aCodecDerivedFromTheOneForBoolReadsItsOwnElements) {
  for (bool async : {false, true}) {
    std::vector<WireSwitch> v;
    readReplyFrom(async, std::string("\x02\0\0\0\0\0\0\0\x01\x00", 10), &v);
    EXPECT_TRUE(v.size() == 2 && v[0].setting == 1 && v[1].setting == -1);

    WireSwitch a[2];
    readReplyFrom(async, std::string("\x00\x01", 2), &a);
    EXPECT_TRUE(a[0].setting == -1 && a[1].setting == 1);
  }
}

// a variant is destroyed according to its tag, so its tag has to name the
// payload it holds at every point where reading into it can fail. The tag in
// a reply used to be received straight into the variant, ahead of the payload:
// a reply that ended inside the tag's four bytes left part of a new tag over
// the old payload, and that payload was then destroyed as another type (or a
// payload it owned was never destroyed).
template <typename V, typename Same>
static void expectACutOffTagToLeave(const V& was, char tagByte, const Same& same) {
  // the blocking read
  {
    int fds[2] = {-1, -1};
    EXPECT_TRUE(::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
    fdwrite(fds[1], &tagByte, 1);
    ::close(fds[1]);

    V got(was);
    EXPECT_EXCEPTION(net::io<V>::read(fds[0], &got));
    EXPECT_TRUE(same(got));
    ::close(fds[0]);
  }

  // the incremental read, where the tag may also just be slow to arrive, and
  // which may be stepped again after it has failed
  {
    int fds[2] = {-1, -1};
    EXPECT_TRUE(::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);

    V got(was);
    typename net::io<V>::async_read_state st;
    net::io<V>::prepare(&st);

    fdwrite(fds[1], &tagByte, 1);
    EXPECT_FALSE(net::io<V>::accum(fds[0], &st, &got));
    EXPECT_TRUE(same(got));

    const char zero = 0;
    fdwrite(fds[1], &zero, 1);
    EXPECT_FALSE(net::io<V>::accum(fds[0], &st, &got));
    EXPECT_TRUE(same(got));

    ::close(fds[1]);
    EXPECT_EXCEPTION(net::io<V>::accum(fds[0], &st, &got));
    EXPECT_TRUE(same(got));
    EXPECT_EXCEPTION(net::io<V>::accum(fds[0], &st, &got));
    EXPECT_TRUE(same(got));
    ::close(fds[0]);
  }
}

TEST(Net, aReplyCutOffInsideAVariantTagLeavesTheVariantAsItWas) {
  const std::string text(64, 'x'); // too long to be stored inside the string

  // holding a string, and sent the first byte of the tag of an int
  using IorS = variant<int, std::string>;
  expectACutOffTagToLeave(IorS(text), '\x00', [&](const IorS& v) {
    return v.get<std::string>() != nullptr && *v.get<std::string>() == text;
  });

  // holding an int, and sent the first byte of the tag of a payload with a
  // destructor, which must not run for a payload that was never there
  using IorC = variant<int, CountedPayload>;
  CountedPayload::live = 0;
  expectACutOffTagToLeave(IorC(42), '\x01', [](const IorC& v) {
    return v.get<int>() != nullptr && *v.get<int>() == 42;
  });
  EXPECT_EQ(CountedPayload::live, 0);

  // and the same for a variant with named constructors
  expectACutOffTagToLeave(WireNumOrText::text(text), '\x00', [&](const WireNumOrText& v) {
    return v == WireNumOrText::text(text);
  });
}

TEST(Net, aRejectedVariantTagLeavesTheVariantAsItWas) {
  // a whole tag that names no constructor is not stored either. (The variant
  // is destroyed by hand here, after its tag has been checked: a variant left
  // holding such a tag used to end the process when it was destroyed.)
  using IorS = variant<int, std::string>;
  const std::string text(64, 'x');

  for (bool async : {false, true}) {
    int fds[2] = {-1, -1};
    EXPECT_TRUE(::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
    fdwrite(fds[1], static_cast<uint32_t>(7));
    fdwrite(fds[1], static_cast<int>(42));
    ::close(fds[1]);

    alignas(IorS) char mem[sizeof(IorS)];
    IorS* got = new (mem) IorS(text);
    EXPECT_EXCEPTION(readReply(async, fds[0], got));
    EXPECT_EQ(got->unsafeTag(), uint32_t(1));
    EXPECT_TRUE(*got->get<std::string>() == text);
    got->~IorS();
    ::close(fds[0]);
  }
}

TEST(Net, aVariantThatIsReadIntoGivesUpItsOldPayload) {
  // the payload that a variant holds when a reply is read into it is
  // destroyed (once, as what it is) when the new tag is known, rather than
  // being written over
  using IorC = variant<int, CountedPayload>;
  CountedPayload::live = 0;

  for (bool async : {false, true}) {
    int fds[2] = {-1, -1};

    // a counted payload, replaced by an int
    EXPECT_TRUE(::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
    fdwrite(fds[1], static_cast<uint32_t>(0));
    fdwrite(fds[1], static_cast<int>(7));
    ::close(fds[1]);
    {
      IorC got{CountedPayload(3)};
      EXPECT_EQ(CountedPayload::live, 1);
      readReply(async, fds[0], &got);
      EXPECT_TRUE(got.get<int>() != nullptr && *got.get<int>() == 7);
      EXPECT_EQ(CountedPayload::live, 0);
    }
    ::close(fds[0]);

    // ... and by another counted payload
    EXPECT_TRUE(::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
    fdwrite(fds[1], static_cast<uint32_t>(1));
    fdwrite(fds[1], static_cast<int>(9));
    ::close(fds[1]);
    {
      IorC got{CountedPayload(3)};
      readReply(async, fds[0], &got);
      EXPECT_TRUE(got.get<CountedPayload>() != nullptr && got.get<CountedPayload>()->value == 9);
      EXPECT_EQ(CountedPayload::live, 1);
    }
    EXPECT_EQ(CountedPayload::live, 0);
    ::close(fds[0]);

    // a reply cut off after its tag leaves the (empty) payload that the tag
    // names, to be destroyed as that
    EXPECT_TRUE(::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
    fdwrite(fds[1], static_cast<uint32_t>(1));
    fdwrite(fds[1], "\x09", 1);
    ::close(fds[1]);
    {
      IorC got(42);
      EXPECT_EXCEPTION(readReply(async, fds[0], &got));
      EXPECT_TRUE(got.get<CountedPayload>() != nullptr);
      EXPECT_EQ(CountedPayload::live, 1);
    }
    EXPECT_EQ(CountedPayload::live, 0);
    ::close(fds[0]);

    // a variant with named constructors starts out holding nothing
    const std::string text(64, 'x');
    EXPECT_TRUE(::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
    fdwrite(fds[1], static_cast<uint32_t>(1));
    fdwrite(fds[1], text);
    fdwrite(fds[1], static_cast<uint32_t>(0));
    fdwrite(fds[1], static_cast<int>(7));
    ::close(fds[1]);
    {
      WireNumOrText got;
      readReply(async, fds[0], &got);
      EXPECT_TRUE(got == WireNumOrText::text(text));
      readReply(async, fds[0], &got);
      EXPECT_TRUE(got == WireNumOrText::num(7));
    }
    ::close(fds[0]);
  }
}

struct NoScheduler : net::AsyncScheduler {
  void enqueue(net::AsyncReader*) override { }
};

TEST(Net, anAsyncRPCResultIsNotRetaggedByAReplyCutOffInsideItsTag) {
  // an asynchronous RPC accumulates each reply into one result that it keeps
  // between replies, so a reply that ends inside its tag must leave that
  // result as it was (here an int, with no payload to destroy)
  using IorC = variant<int, CountedPayload>;
  CountedPayload::live = 0;

  int fds[2] = {-1, -1};
  EXPECT_TRUE(::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
  char request[64];
  {
    NoScheduler sched;
    int s = fds[0];
    net::AsyncRPCFunc<IorC()> f(&sched, &s, 0);

    // a whole reply
    int seen = 0;
    f([&](const IorC& r) { if (const auto* c = r.get<CountedPayload>()) { seen = c->value; } });
    EXPECT_TRUE(::recv(fds[1], request, sizeof(request), 0) > 0);
    fdwrite(fds[1], static_cast<uint32_t>(1));
    fdwrite(fds[1], static_cast<int>(9));
    for (size_t i = 0; i < 100 && !f.readAndFinish(); ++i) { }
    EXPECT_EQ(seen, 9);
    EXPECT_EQ(CountedPayload::live, 0);

    // then one byte of the next reply's tag, and the end of the stream
    f([](const IorC&) { });
    EXPECT_TRUE(::recv(fds[1], request, sizeof(request), 0) > 0);
    fdwrite(fds[1], "\x01", 1);
    ::close(fds[1]);
    EXPECT_FALSE(f.readAndFinish());
    EXPECT_EXCEPTION(f.readAndFinish());
  }
  EXPECT_EQ(CountedPayload::live, 0);
  ::close(fds[0]);
}

TEST(Net, aClaimedLengthDoesNotSizeTheReadBuffer) {
  // the length of a string or vector arrives before the data behind it, so a
  // peer can claim a size it will never send. Sizing the target from the
  // claim alone let a couple of dozen bytes name any amount of memory; the
  // buffer now grows as the data arrives, so a claim the peer cannot back
  // fails on the read that runs out.
  int fds[2] = {-1, -1};
  EXPECT_TRUE(::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);

  // a claim of 1GiB with nothing behind it, and the writer gone
  fdwrite(fds[1], static_cast<size_t>(1) << 30);
  ::close(fds[1]);

  std::string s;
  EXPECT_EXCEPTION(fdread(fds[0], &s));
  ::close(fds[0]);

  // an ordinary string of each shape still round-trips, including one larger
  // than a single chunk of the incremental read (the writer runs on its own
  // thread: more than the socket buffer holds is in flight at once)
  EXPECT_TRUE(::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
  std::string sent(128 * 1024, 'x');
  std::thread w([&]() {
    fdwrite(fds[1], sent);
    fdwrite(fds[1], std::string());
  });

  std::string got;
  fdread(fds[0], &got);
  EXPECT_TRUE(got == sent);
  fdread(fds[0], &got);
  EXPECT_TRUE(got.empty());

  w.join();
  ::close(fds[0]);
  ::close(fds[1]);
}

// The header-only client (hobbes/net.H) reads the results of its calls with
// readers of its own. Each takes a length from the server before the data
// behind it, and sized what it read into from that length alone: eight bytes
// from whoever answered named any amount of memory. They now grow what they
// read into as the data arrives.
namespace {
template <typename T>
size_t capacityAfterAnUnbackedClaim(size_t claim, bool async) {
  int fds[2] = {-1, -1};
  if (::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) != 0) { throw std::runtime_error("socketpair"); }
  fdwrite(fds[1], claim);
  ::close(fds[1]);

  net::NetREPLSocket sock(fds[0]);
  T x;
  bool threw = false;
  try {
    if (async) {
      typename net::io<T>::async_read_state st;
      net::io<T>::prepare(&st);
      for (size_t i = 0; i < 1000 && !net::io<T>::accum(sock, &st, &x); ++i) { }
    } else {
      net::io<T>::read(sock, &x);
    }
  } catch (std::exception&) {
    threw = true;
  }
  ::close(fds[0]);
  if (!threw) { throw std::runtime_error("a length with nothing behind it was read as a value"); }
  return x.capacity();
}

template <typename T>
T sentAndReadBack(const T& sent, bool async) {
  int fds[2] = {-1, -1};
  if (::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) != 0) { throw std::runtime_error("socketpair"); }
  // (the writer runs on its own thread: more than the socket holds is in flight)
  std::thread w([&]() {
    try {
      net::NetREPLSocket out(fds[1]);
      net::io<T>::write(out, sent);
    } catch (std::exception&) {
      // (the reader gave up, and says why)
    }
  });

  net::NetREPLSocket in(fds[0]);
  T got;
  try {
    if (async) {
      typename net::io<T>::async_read_state st;
      net::io<T>::prepare(&st);
      while (!net::io<T>::accum(in, &st, &got)) { }
    } else {
      net::io<T>::read(in, &got);
    }
  } catch (...) {
    // (so that a writer waiting for room is not waited for)
    ::shutdown(fds[0], SHUT_RDWR);
    ::shutdown(fds[1], SHUT_RDWR);
    w.join();
    ::close(fds[0]);
    ::close(fds[1]);
    throw;
  }
  w.join();
  ::close(fds[0]);
  ::close(fds[1]);
  return got;
}
}

TEST(Net, aClaimedLengthDoesNotSizeAClientRead) {
  using Ints    = std::vector<int>;
  using Strings = std::vector<std::string>;
  const size_t aMiB = static_cast<size_t>(1) << 20;

  for (bool async : {false, true}) {
    // 1GiB of each, claimed and not sent
    const size_t claim = static_cast<size_t>(1) << 30;
    EXPECT_TRUE(capacityAfterAnUnbackedClaim<std::string>(claim, async) < aMiB);
    EXPECT_TRUE(capacityAfterAnUnbackedClaim<Ints>(claim, async) * sizeof(int) < aMiB);
    EXPECT_TRUE(capacityAfterAnUnbackedClaim<Strings>(claim, async) * sizeof(std::string) < aMiB);

    // and a count that no container could hold
    const size_t most = std::numeric_limits<size_t>::max();
    EXPECT_TRUE(capacityAfterAnUnbackedClaim<std::string>(most, async) < aMiB);
    EXPECT_EQ(capacityAfterAnUnbackedClaim<Ints>(most, async), static_cast<size_t>(0));
    EXPECT_EQ(capacityAfterAnUnbackedClaim<Strings>(most, async), static_cast<size_t>(0));

    // what is really sent still arrives, when it is larger than one step of
    // the read, exactly one step, one element, or nothing
    Ints ints(100000);
    for (size_t i = 0; i < ints.size(); ++i) { ints[i] = static_cast<int>(i * 7); }
    EXPECT_TRUE(sentAndReadBack(ints, async) == ints);
    EXPECT_TRUE(sentAndReadBack(Ints(net::maxClaimedLengthStepBytes / sizeof(int), 3), async) == Ints(net::maxClaimedLengthStepBytes / sizeof(int), 3));
    EXPECT_TRUE(sentAndReadBack(Ints(1, 42), async) == Ints(1, 42));
    EXPECT_TRUE(sentAndReadBack(Ints(), async).empty());

    const std::string text(3 * net::maxClaimedLengthStepBytes + 17, 'x');
    EXPECT_TRUE(sentAndReadBack(text, async) == text);
    EXPECT_TRUE(sentAndReadBack(std::string(net::maxClaimedLengthStepBytes, 'y'), async) == std::string(net::maxClaimedLengthStepBytes, 'y'));
    EXPECT_TRUE(sentAndReadBack(std::string("z"), async) == "z");
    EXPECT_TRUE(sentAndReadBack(std::string(), async).empty());

    Strings strs;
    for (size_t i = 0; i < 5000; ++i) { strs.push_back(std::string(i % 40, static_cast<char>('a' + (i % 26)))); }
    strs.push_back(text);
    EXPECT_TRUE(sentAndReadBack(strs, async) == strs);
    EXPECT_TRUE(sentAndReadBack(Strings(), async).empty());
  }
}

// The elements of a vector or a map are read as they arrive, so the room a
// reply is given follows what was sent of it. A value of a type that is sent
// as no bytes (unit, and a pair or a tuple of nothing else) never has to
// arrive, so a count of such values is all there is to go by: it is read up
// to what one step of a read makes room for, and refused past that.
namespace {
template <typename T>
size_t sizeAfterARefusedCount(size_t claim, bool async) {
  int fds[2] = {-1, -1};
  if (::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) != 0) { throw std::runtime_error("socketpair"); }
  fdwrite(fds[1], claim);
  ::close(fds[1]);

  net::NetREPLSocket sock(fds[0]);
  T x;
  bool refused = false;
  try {
    if (async) {
      typename net::io<T>::async_read_state st;
      net::io<T>::prepare(&st);
      for (size_t i = 0; i < 1000 && !net::io<T>::accum(sock, &st, &x); ++i) { }
    } else {
      net::io<T>::read(sock, &x);
    }
  } catch (std::length_error&) {
    refused = true;
  }
  ::close(fds[0]);
  if (!refused) { throw std::runtime_error("a count past what is read at a time was not refused"); }
  return x.size();
}
}

TEST(Net, aCountOfValuesSentAsNoBytesIsHeldToOneStepOfARead) {
  using Units     = std::vector<unit>;
  using UnitPairs = std::vector<std::pair<unit, unit>>;
  using UnitTups  = std::vector<tuple<unit, std::pair<unit, unit>>>;
  using UnitMap   = std::map<unit, unit>;
  using UnitMaps  = std::vector<std::map<unit, unit>>;
  using Tagged    = std::vector<std::pair<unit, int>>;
  using IntMap    = std::map<int, int>;

  const size_t unitsAtATime = net::maxClaimedLengthStepBytes / sizeof(unit);
  const size_t pairsAtATime = net::maxClaimedLengthStepBytes / sizeof(std::pair<unit, unit>);

  for (bool async : {false, true}) {
    // a count that nothing has to follow
    for (size_t claim : {static_cast<size_t>(50000000), static_cast<size_t>(1) << 40, unitsAtATime + 1}) {
      EXPECT_EQ(sizeAfterARefusedCount<Units>(claim, async), static_cast<size_t>(0));
      EXPECT_EQ(sizeAfterARefusedCount<UnitPairs>(claim, async), static_cast<size_t>(0));
      EXPECT_EQ(sizeAfterARefusedCount<UnitTups>(claim, async), static_cast<size_t>(0));
      EXPECT_EQ(sizeAfterARefusedCount<UnitMap>(claim, async), static_cast<size_t>(0));
    }
    EXPECT_EQ(sizeAfterARefusedCount<UnitPairs>(pairsAtATime + 1, async), static_cast<size_t>(0));
    EXPECT_EQ(sizeAfterARefusedCount<UnitMap>(pairsAtATime + 1, async), static_cast<size_t>(0));

    // counts up to one step are read as they were
    EXPECT_EQ(sentAndReadBack(Units(), async).size(), static_cast<size_t>(0));
    EXPECT_EQ(sentAndReadBack(Units(3), async).size(), static_cast<size_t>(3));
    EXPECT_EQ(sentAndReadBack(Units(unitsAtATime), async).size(), unitsAtATime);
    EXPECT_EQ(sentAndReadBack(UnitPairs(1000), async).size(), static_cast<size_t>(1000));
    EXPECT_EQ(sentAndReadBack(UnitPairs(pairsAtATime), async).size(), pairsAtATime);
    EXPECT_EQ(sentAndReadBack(UnitTups(17), async).size(), static_cast<size_t>(17));
    EXPECT_EQ(sentAndReadBack(UnitMap(), async).size(), static_cast<size_t>(0));
    UnitMap one;
    one[unit()] = unit();
    EXPECT_EQ(sentAndReadBack(one, async).size(), static_cast<size_t>(1));

    // and the count of anything that is sent as bytes is not held to a step:
    // an element with a unit beside an int, a map (its own count is sent), and
    // a map of ints
    Tagged tagged(100000);
    for (size_t i = 0; i < tagged.size(); ++i) { tagged[i].second = static_cast<int>(i * 3); }
    EXPECT_TRUE(sentAndReadBack(tagged, async) == tagged);
    EXPECT_EQ(sentAndReadBack(UnitMaps(100000, one), async).size(), static_cast<size_t>(100000));
    IntMap ints;
    for (int i = 0; i < 100000; ++i) { ints[i] = i * 5; }
    EXPECT_TRUE(sentAndReadBack(ints, async) == ints);
  }
}

// A map in a reply is read by a blocking client all at once and by an
// asynchronous client in steps, and both read the same map from the same
// bytes: each pair into a key and a value that hold nothing of the pair
// before, the later of two pairs with one key kept, and nothing kept of what
// the map held before the reply.
namespace {
struct ReplyBytes {
  std::vector<uint8_t> bytes;
  template <typename T>
  ReplyBytes& operator<<(T x) {
    const auto* p = reinterpret_cast<const uint8_t*>(&x);
    this->bytes.insert(this->bytes.end(), p, p + sizeof(T));
    return *this;
  }
};

// read a reply into 'x', all at once or in steps (with the reply arriving a
// byte at a time for the steps, so that every state is stepped through)
template <typename T>
void readReplyBytes(const ReplyBytes& reply, bool async, T* x) {
  int fds[2] = {-1, -1};
  if (::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) != 0) { throw std::runtime_error("socketpair"); }
  try {
    net::NetREPLSocket in(fds[0]);
    if (async) {
      typename net::io<T>::async_read_state st;
      net::io<T>::prepare(&st);
      bool done = false;
      for (uint8_t b : reply.bytes) {
        if (done) { throw std::runtime_error("a reply was read before all of it was sent"); }
        fdwrite(fds[1], reinterpret_cast<const char*>(&b), 1);
        // (a step is taken only when there is something for it to read)
        struct pollfd pfd = {fds[0], POLLIN, 0};
        while (!done && ::poll(&pfd, 1, 0) == 1) { done = net::io<T>::accum(in, &st, x); }
      }
      // (a step that was left to take reads the end of the reply, and says so)
      ::shutdown(fds[1], SHUT_WR);
      for (size_t i = 0; i < 64 && !done; ++i) { done = net::io<T>::accum(in, &st, x); }
      if (!done) { throw std::runtime_error("a reply was not read when all of it was sent"); }
    } else {
      fdwrite(fds[1], reinterpret_cast<const char*>(reply.bytes.data()), reply.bytes.size());
      net::io<T>::read(in, x);
    }
  } catch (...) {
    ::close(fds[0]);
    ::close(fds[1]);
    throw;
  }
  ::close(fds[0]);
  ::close(fds[1]);
}
}

TEST(Net, aMapInAReplyIsReadTheSameAtOnceAndInSteps) {
  using Ints   = std::map<int32_t, int32_t>;
  using Nested = std::map<int32_t, Ints>;
  using Lists  = std::map<int32_t, std::vector<std::string>>;

  // {1:{10:100, 11:101}, 2:{20:200}}
  ReplyBytes nested;
  nested << static_cast<size_t>(2)
         << static_cast<int32_t>(1) << static_cast<size_t>(2) << static_cast<int32_t>(10) << static_cast<int32_t>(100) << static_cast<int32_t>(11) << static_cast<int32_t>(101)
         << static_cast<int32_t>(2) << static_cast<size_t>(1) << static_cast<int32_t>(20) << static_cast<int32_t>(200);
  Nested wantNested;
  wantNested[1][10] = 100;
  wantNested[1][11] = 101;
  wantNested[2][20] = 200;

  // two pairs with one key: (5, 1) and then (5, 2)
  ReplyBytes repeated;
  repeated << static_cast<size_t>(2)
           << static_cast<int32_t>(5) << static_cast<int32_t>(1)
           << static_cast<int32_t>(5) << static_cast<int32_t>(2);
  Ints wantRepeated;
  wantRepeated[5] = 2;

  // the same for a value that is itself read in steps: (7, {8:80, 9:90}) and then (7, {9:91})
  ReplyBytes repeatedNested;
  repeatedNested << static_cast<size_t>(2)
                 << static_cast<int32_t>(7) << static_cast<size_t>(2) << static_cast<int32_t>(8) << static_cast<int32_t>(80) << static_cast<int32_t>(9) << static_cast<int32_t>(90)
                 << static_cast<int32_t>(7) << static_cast<size_t>(1) << static_cast<int32_t>(9) << static_cast<int32_t>(91);
  Nested wantRepeatedNested;
  wantRepeatedNested[7][9] = 91;

  // an empty map
  ReplyBytes none;
  none << static_cast<size_t>(0);

  for (bool async : {false, true}) {
    Nested n;
    readReplyBytes(nested, async, &n);
    EXPECT_TRUE(n == wantNested);

    Ints r;
    readReplyBytes(repeated, async, &r);
    EXPECT_TRUE(r == wantRepeated);

    Nested rn;
    readReplyBytes(repeatedNested, async, &rn);
    EXPECT_TRUE(rn == wantRepeatedNested);

    // a map that held something is left holding what was sent, and no more
    Nested held;
    held[1][12] = 102;
    held[3][30] = 300;
    readReplyBytes(nested, async, &held);
    EXPECT_TRUE(held == wantNested);
    readReplyBytes(none, async, &held);
    EXPECT_TRUE(held.empty());

    Ints heldInts;
    heldInts[5] = 9;
    heldInts[6] = 9;
    readReplyBytes(repeated, async, &heldInts);
    EXPECT_TRUE(heldInts == wantRepeated);

    // and maps as they are written are read as they were
    Lists lists;
    for (int32_t i = 0; i < 500; ++i) {
      for (int32_t j = 0; j < i % 7; ++j) { lists[i].push_back(std::string(static_cast<size_t>(j), 'q')); }
    }
    lists[1000]; // (a key with nothing after a key with something)
    EXPECT_TRUE(sentAndReadBack(lists, async) == lists);
    EXPECT_TRUE(sentAndReadBack(wantNested, async) == wantNested);
  }
}

// A reply is retired -- its continuation taken, its read state renewed, its
// reader off the queue -- before its continuation runs. The continuation ran
// first, so one that threw (or that called step() itself) left a read state
// that had finished at the front of the queue; the next step() handed it back
// to its reader, which read the _next_ reply into the vector it had already
// filled and went on past its end for as long as the server sent.
namespace {
struct QueueScheduler : net::AsyncScheduler {
  std::queue<net::AsyncReader*> q;
  void enqueue(net::AsyncReader* r) override { this->q.push(r); }
  void dequeue() override { this->q.pop(); }
  void step() { while (!this->q.empty() && this->q.front()->readAndFinish()) { } }
};
void sendStrings(int fd, const std::vector<std::string>& xs) {
  net::NetREPLSocket out(fd);
  net::io<std::vector<std::string>>::write(out, xs);
}
}

TEST(Net, anAsyncReplyIsRetiredBeforeItsCallbackRuns) {
  using Strings = std::vector<std::string>;
  int fds[2] = {-1, -1};
  EXPECT_TRUE(::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
  {
    QueueScheduler sched;
    int s = fds[0];
    net::AsyncRPCFunc<Strings()> f(&sched, &s, 0);

    // a continuation that throws has still consumed its reply, and the next
    // reply goes to the next continuation
    Strings second;
    bool reject = true;
    f([&](const Strings&) { if (reject) { throw std::runtime_error("rejected"); } });
    f([&](const Strings& r) { second = r; });
    EXPECT_EQ(sched.q.size(), static_cast<size_t>(2));
    sendStrings(fds[1], Strings({"a"}));
    sendStrings(fds[1], Strings({"x", "y", "z"}));

    size_t threw = 0;
    for (size_t i = 0; i < 100 && !sched.q.empty(); ++i) {
      try {
        sched.step();
      } catch (std::exception& ex) {
        EXPECT_EQ(std::string(ex.what()), std::string("rejected"));
        ++threw;
      }
    }
    EXPECT_EQ(threw, static_cast<size_t>(1));
    EXPECT_TRUE(sched.q.empty());
    EXPECT_TRUE(second == Strings({"x", "y", "z"}));

    // a continuation that steps the client itself has the next reply read by
    // the next continuation, in order, from inside it
    std::vector<Strings> seen;
    f([&](const Strings& r) {
      seen.push_back(r);
      // (a step reads what there is to read, so it can take a few to finish a reply)
      for (size_t i = 0; i < 100 && !sched.q.empty(); ++i) { sched.step(); }
      seen.push_back(Strings({"outer done"}));
    });
    f([&](const Strings& r) { seen.push_back(r); });
    sendStrings(fds[1], Strings({"first", "reply"}));
    sendStrings(fds[1], Strings({"second"}));
    for (size_t i = 0; i < 100 && !sched.q.empty(); ++i) { sched.step(); }
    EXPECT_TRUE(sched.q.empty());
    EXPECT_EQ(seen.size(), static_cast<size_t>(3));
    if (seen.size() == 3) {
      EXPECT_TRUE(seen[0] == Strings({"first", "reply"}));
      EXPECT_TRUE(seen[1] == Strings({"second"}));
      EXPECT_TRUE(seen[2] == Strings({"outer done"}));
    }
  }
  ::close(fds[0]);
  ::close(fds[1]);
}

// the same through a client made with DEFINE_ASYNC_NET_CLIENT, whose step()
// and queue these are
TEST_UNAUTHENTICATED(Net, anAsyncClientSurvivesAContinuationThatThrowsOrSteps) {
  AsyncClient c("127.0.0.1", "127.0.0.1", testServerPort());
  auto drain = [&](size_t* threw) {
    for (size_t i = 0; i < 100000 && c.pendingRequests() > 0; ++i) {
      try {
        c.step();
      } catch (std::exception&) {
        ++*threw;
      }
      if (c.pendingRequests() > 0) { std::this_thread::sleep_for(std::chrono::microseconds(100)); }
    }
  };

  // a continuation that throws has consumed its reply; the replies after it
  // go to the continuations after it, whole
  NameCounts counts;
  std::string text;
  int sum = 0;
  bool reject = true;
  c.misc("a", 3, [&](const NameCounts&) { if (reject) { throw std::runtime_error("rejected"); } });
  c.misc("b", 40, [&](const NameCounts& r) { counts = r; });
  c.doit([&](const std::string& r) { text = r; });
  c.add(19, 23, [&](int r) { sum = r; });
  EXPECT_EQ(c.pendingRequests(), static_cast<size_t>(4));

  size_t threw = 0;
  drain(&threw);
  EXPECT_EQ(threw, static_cast<size_t>(1));
  EXPECT_EQ(c.pendingRequests(), static_cast<size_t>(0));
  EXPECT_EQ(counts.size(), static_cast<size_t>(41));
  EXPECT_EQ(counts["b_40"], static_cast<size_t>(40));
  EXPECT_EQ(text, "missiles launched");
  EXPECT_EQ(sum, 42);

  // a continuation that steps the client itself
  std::vector<std::string> order;
  c.misc("c", 5, [&](const NameCounts& r) {
    order.push_back("first:" + str::from(r.size()));
    size_t inner = 0;
    drain(&inner);
    order.push_back("first done");
  });
  c.misc("d", 7, [&](const NameCounts& r) { order.push_back("second:" + str::from(r.size())); });
  c.add(1, 2, [&](int r) { order.push_back("third:" + str::from(r)); });

  threw = 0;
  drain(&threw);
  EXPECT_EQ(threw, static_cast<size_t>(0));
  EXPECT_EQ(c.pendingRequests(), static_cast<size_t>(0));
  EXPECT_TRUE(order == std::vector<std::string>({"first:6", "second:8", "third:3", "first done"}));
}

// a reader with nothing awaiting a reply reads nothing
TEST(Net, anAsyncReaderWithNothingPendingReadsNothing) {
  int fds[2] = {-1, -1};
  EXPECT_TRUE(::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
  {
    QueueScheduler sched;
    int s = fds[0];
    net::AsyncRPCFunc<std::vector<std::string>()> f(&sched, &s, 0);

    // a reply that nobody asked for
    sendStrings(fds[1], std::vector<std::string>({"unasked"}));
    sched.q.push(&f); // (as a scheduler that kept a finished reader queued has it)
    EXPECT_TRUE(f.readAndFinish());
    EXPECT_TRUE(sched.q.empty());
  }
  ::close(fds[0]);
  ::close(fds[1]);
}

// and a read state that has finished reads no more, whoever hands it back
TEST(Net, aFinishedAsyncReadStateReadsNoMore) {
  using Strings = std::vector<std::string>;
  int fds[2] = {-1, -1};
  EXPECT_TRUE(::socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
  net::setBlockingBit(fds[0], false);
  net::NetREPLSocket in(fds[0]);

  sendStrings(fds[1], Strings({"a", "b"}));
  sendStrings(fds[1], Strings({"these", "belong", "to", "the", "next", "read"}));

  Strings got;
  net::io<Strings>::async_read_state st;
  net::io<Strings>::prepare(&st);
  for (size_t i = 0; i < 100 && !net::io<Strings>::accum(in, &st, &got); ++i) { }
  EXPECT_TRUE(got == Strings({"a", "b"}));
  for (size_t i = 0; i < 10; ++i) {
    EXPECT_TRUE(net::io<Strings>::accum(in, &st, &got));
  }
  EXPECT_TRUE(got == Strings({"a", "b"}));

  // the next reply is still there, whole, for a read of its own
  Strings next;
  net::io<Strings>::prepare(&st);
  for (size_t i = 0; i < 100 && !net::io<Strings>::accum(in, &st, &next); ++i) { }
  EXPECT_EQ(next.size(), static_cast<size_t>(6));

  ::close(fds[0]);
  ::close(fds[1]);
}

// A Server that is not the compiler's has its replies written for it with
// plain writes. A peer that asked and left had them raise SIGPIPE, which ends
// a process that has not ignored it: one connection, and the application that
// embeds the server is gone. The write now fails instead, and the connection
// is dropped.
namespace {
#if defined(MSG_NOSIGNAL)
const int probeSendFlags = MSG_NOSIGNAL;
#else
const int probeSendFlags = 0; // (accepted sockets have SO_NOSIGPIPE here)
#endif

class RejectingServer : public NullNetREPLServer {
public:
  std::atomic<int>  lastConnection{-1};
  std::atomic<bool> awaitDeparture{false};
  std::atomic<bool> sawPeerGone{false};
  std::atomic<int>  rejected{0};
  std::atomic<int>  disconnected{0};
  std::atomic<bool> rejecting{true};

  void connect(int c) override { this->lastConnection = c; }
  void disconnect(int) override { ++this->disconnected; }

  // every prepare is rejected -- and when the test says so, only once the
  // peer is known to have gone, so that the reply that reports the rejection
  // is certainly written to a broken connection
  ExprPtr readExpr(const std::string&) override {
    if (this->awaitDeparture) {
      for (size_t i = 0; i < 500 && !this->sawPeerGone; ++i) {
        if (::send(this->lastConnection, "x", 1, probeSendFlags) < 0 && (errno == EPIPE || errno == ECONNRESET)) {
          this->sawPeerGone = true;
        } else {
          std::this_thread::sleep_for(std::chrono::milliseconds(10));
        }
      }
    }
    ++this->rejected;
    if (this->rejecting) {
      throw std::runtime_error("not here");
    }
    return ExprPtr();
  }
};

// a listener for a RejectingServer, served by an event loop on a thread of
// its own for as long as this lives (a listener is served by the loop of the
// thread that installs it)
struct RejectingListener {
  RejectingServer   server;
  std::atomic<int>  port{-1};
  std::atomic<bool> ready{false};
  std::atomic<bool> stop{false};
  std::thread       loop;

  RejectingListener() {
    this->loop = std::thread([this]() {
      int listener = -1;
      for (int p = 11701; p < 11801 && listener < 0; ++p) {
        try {
          listener = installNetREPL(p, &this->server);
          this->port = p;
        } catch (std::exception&) {
        }
      }
      this->ready = true;
      if (listener >= 0) {
        runEventLoop([this] { return this->stop.load(); });
        unregisterEventHandler(listener);
        ::close(listener);
      }
    });
    while (!this->ready) { std::this_thread::sleep_for(std::chrono::milliseconds(1)); }
  }
  ~RejectingListener() {
    this->stop = true;
    this->loop.join();
  }
};

// SIGPIPE counted, rather than left to its default action (which is to end
// this process), for as long as this lives
volatile sig_atomic_t sigpipesSeen = 0;
void countSIGPIPE(int) { sigpipesSeen = sigpipesSeen + 1; }
struct CountingSIGPIPE {
  struct sigaction before;
  CountingSIGPIPE() {
    struct sigaction count;
    memset(&count, 0, sizeof(count));
    count.sa_handler = &countSIGPIPE;
    sigemptyset(&count.sa_mask);
    sigpipesSeen = 0;
    sigaction(SIGPIPE, &count, &this->before);
  }
  ~CountingSIGPIPE() { sigaction(SIGPIPE, &this->before, nullptr); }
};

// the request to prepare an expression: int -> int
std::string prepareRequest() {
  std::vector<uint8_t> ity, oty;
  encode(primty("int"), &ity);
  encode(primty("int"), &oty);

  const uint32_t version = 0x00010000;
  const uint8_t  cmd     = 0;
  const exprid   eid     = 1;
  std::string r;
  r.append(reinterpret_cast<const char*>(&version), sizeof(version));
  r.append(reinterpret_cast<const char*>(&cmd), sizeof(cmd));
  r.append(reinterpret_cast<const char*>(&eid), sizeof(eid));
  r += sizedField("\\x.x");
  r += sizedField(std::string(ity.begin(), ity.end()));
  r += sizedField(std::string(oty.begin(), oty.end()));
  return r;
}

}

TEST_UNAUTHENTICATED(Net, aCustomServerAnsweringAPeerThatLeftIsNotSentSIGPIPE) {
  RejectingListener listening;
  const int port = listening.port;
  EXPECT_TRUE(port > 0);
  RejectingServer& server = listening.server;

  CountingSIGPIPE counting;

  // a peer that stays is told why its request was refused
  {
    int fd = connectForHandshake(port);
    EXPECT_TRUE(sendRaw(fd, prepareRequest()));
    EXPECT_EQ(recvStatus(fd), 0);
    EXPECT_EQ(recvSizedField(fd), "not here");
    ::close(fd);
  }

  // (the first peer's disconnect is counted before the next is looked for)
  for (size_t i = 0; i < 2000 && server.disconnected < 1; ++i) {
    std::this_thread::sleep_for(std::chrono::milliseconds(5));
  }
  EXPECT_EQ(server.disconnected.load(), 1);

  // a peer that asks and leaves
  const int rejectedBefore     = server.rejected;
  const int disconnectedBefore = server.disconnected;
  server.sawPeerGone    = false;
  server.awaitDeparture = true;
  {
    int fd = connectForHandshake(port);
    EXPECT_TRUE(sendRaw(fd, prepareRequest()));
    ::close(fd);
  }
  // ... was still answered (to nobody), and then dropped
  for (size_t i = 0; i < 2000 && server.disconnected < disconnectedBefore + 1; ++i) {
    std::this_thread::sleep_for(std::chrono::milliseconds(5));
  }
  server.awaitDeparture = false;
  EXPECT_EQ(server.rejected.load(), rejectedBefore + 1);
  EXPECT_TRUE(server.sawPeerGone.load());
  EXPECT_EQ(server.disconnected.load(), disconnectedBefore + 1);
  EXPECT_EQ(static_cast<int>(sigpipesSeen), 0);

  // and the server serves the next peer
  {
    int fd = connectForHandshake(port);
    EXPECT_TRUE(sendRaw(fd, prepareRequest()));
    EXPECT_EQ(recvStatus(fd), 0);
    EXPECT_EQ(recvSizedField(fd), "not here");
    ::close(fd);
  }
  {
    SyncClient c("localhost", testServerPort());
    EXPECT_EQ(c.add(20, 22), 42);
  }
}

// The name of a peer is looked up with a reentrant call (getnameinfo, not
// gethostbyaddr, which answers out of storage every thread shares and holds a
// process-wide lock while it waits for the resolver).
TEST_UNAUTHENTICATED(Net, peersAreNamedFromManyThreadsAtOnce) {
  const int port = testServerPort();

  int one = connectSocket("localhost", port);
  const std::string name = remoteHostname(one);
  EXPECT_FALSE(name.empty());
  EXPECT_EQ(remotePort(one), port);
  ::close(one);

  std::atomic<int> same{0};
  std::vector<std::thread> ts;
  for (size_t t = 0; t < 8; ++t) {
    ts.emplace_back([&]() {
      try {
        int fd = connectSocket("localhost", port);
        bool ok = true;
        for (size_t i = 0; i < 20; ++i) {
          ok = ok && remoteHostname(fd) == name;
        }
        ::close(fd);
        if (ok) { ++same; }
      } catch (std::exception&) {
      }
    });
  }
  for (auto& t : ts) { t.join(); }
  EXPECT_EQ(same.load(), 8);

  // a descriptor that is not a connected socket is an error, not a name
  int notASocket = ::open("/dev/null", O_RDONLY);
  EXPECT_EXCEPTION(remoteHostname(notASocket));
  ::close(notASocket);
}

// Waits for one descriptor are with poll. They were with select, whose
// fd_set holds descriptors below FD_SETSIZE (1024): FD_SET of a larger one
// writes outside the set, on the stack. A process gets descriptors that large
// by having that many open, which whoever connects to it can arrange.
namespace {
// holds descriptors open so that the next one opened is numbered 'atLeast' or
// more; 'ok' is false where the process may not have that many
struct HighDescriptors {
  std::vector<int> held;
  struct rlimit    before;
  bool             raised = false;
  bool             ok     = false;

  explicit HighDescriptors(int atLeast) {
    if (::getrlimit(RLIMIT_NOFILE, &this->before) != 0) { return; }
    const rlim_t need = static_cast<rlim_t>(atLeast) + 64;
    if (this->before.rlim_cur != RLIM_INFINITY && this->before.rlim_cur < need) {
      struct rlimit more = this->before;
      more.rlim_cur = need;
      if (this->before.rlim_max != RLIM_INFINITY && this->before.rlim_max < need) { return; }
      if (::setrlimit(RLIMIT_NOFILE, &more) != 0) { return; }
      this->raised = true;
    }
    for (;;) {
      int fd = ::open("/dev/null", O_RDONLY | O_CLOEXEC);
      if (fd < 0) { return; }
      this->held.push_back(fd);
      if (fd >= atLeast) { break; }
    }
    this->ok = true;
  }
  ~HighDescriptors() {
    for (int fd : this->held) { ::close(fd); }
    if (this->raised) { ::setrlimit(RLIMIT_NOFILE, &this->before); }
  }
};
}

TEST_UNAUTHENTICATED(Net, connectingWorksOnADescriptorPastFDSETSIZE) {
  const int port = testServerPort();

  HighDescriptors high(FD_SETSIZE + 8);
  if (!high.ok) {
    std::cout << "    (skipped: this process may not have " << (FD_SETSIZE + 8) << " descriptors)" << std::endl;
    return;
  }

  int fd = connectSocket("localhost", port);
  EXPECT_TRUE(fd > FD_SETSIZE);
  SyncClient c(fd); // (takes the descriptor, and closes it)
  EXPECT_EQ(c.add(40, 2), 42);
}

// The client of a compiler (hobbes::Client, behind 'connection' types) asks
// the server for the result type of each remote expression, and takes the
// server's word for it. The answer is checked before it is recorded: one that
// does not decode used to leave an entry with no result type behind, which
// printing the connection dereferenced; and one that embeds an expression (a
// file reference names its file with one) had the client compile and run that
// expression when it showed a result.
namespace {
// answers each type query on one connection with the next of 'replies', then
// hangs up
void answerTypeQueries(int listener, const std::vector<std::string>& replies) {
  int c = ::accept(listener, nullptr, nullptr);
  if (c < 0) { return; }
  struct timeval tv;
  tv.tv_sec  = 20;
  tv.tv_usec = 0;
  ::setsockopt(c, SOL_SOCKET, SO_RCVTIMEO, &tv, sizeof(tv));

  auto readN = [&](void* b, size_t n) { return ::recv(c, b, n, MSG_WAITALL) == static_cast<ssize_t>(n); };
  auto readSized = [&]() {
    size_t n = 0;
    if (!readN(&n, sizeof(n)) || n > (1 << 20)) { return false; }
    std::string x(n, '\0');
    return n == 0 || readN(&x[0], n);
  };

  uint32_t version = 0;
  bool ok = readN(&version, sizeof(version));
  for (size_t i = 0; ok && i < replies.size(); ++i) {
    uint8_t cmd = 0;
    exprid  eid = 0;
    ok = readN(&cmd, sizeof(cmd)) && cmd == 1 && readN(&eid, sizeof(eid)) && readSized() && readSized() &&
         sendRaw(c, replies[i]);
  }
  ::close(c);
}
std::string typeReply(const MonoTypePtr& t) {
  std::vector<uint8_t> d;
  encode(t, &d);
  return std::string(1, '\x01') + sizedField(std::string(d.begin(), d.end()));
}
std::string whyNot(const std::function<void()>& f) {
  try { f(); } catch (std::exception& ex) { return ex.what(); }
  return "";
}
}

TEST(Net, aClientChecksTheResultTypeAServerSends) {
  auto la = LexicalAnnotation::null();
  SocketDir dir;
  const std::string path = dir.file("types.sock");
  int listener = allocateFileSocketServer(path);

  const MonoTypePtr embedding =
    Record::make(Record::Members{Record::Member("a", primty("long")), Record::Member("q", texpr(ExprPtr(new Int(42, la))))});

  // (joined, and the listener closed, however this test is left: the client
  // below is gone by then, so the server's read has ended)
  struct Served {
    std::thread t;
    int         listener;
    ~Served() {
      ::shutdown(this->listener, SHUT_RDWR);
      if (this->t.joinable()) { this->t.join(); }
      ::close(this->listener);
    }
  } served{std::thread(), listener};
  served.t = std::thread(&answerTypeQueries, listener, std::vector<std::string>({
    std::string(1, '\x01') + sizedField(std::string("\xff\xff\xff\xff\xff", 5)),  // not a type
    std::string(1, '\x01') + sizedField(""),                                      // nothing
    typeReply(embedding),                                                         // a type with an expression in it
    typeReply(arrayty(primty("int")))                                             // an honest answer
  }));

  {
    hobbes::Client client(path);
    const MonoTypePtr inty = tuplety(list(primty("int")));
    auto query = [&](long i) { client.output(ExprPtr(new Long(i, la)), inty); };

    EXPECT_FALSE(whyNot([&] { query(1); }).empty());
    EXPECT_FALSE(whyNot([&] { query(2); }).empty());
    EXPECT_TRUE(whyNot([&] { query(3); }).find("embeds an expression") != std::string::npos);

    // nothing was recorded for the refused answers, the connection is still
    // in step, and it can be printed
    std::ostringstream before;
    client.show(before);
    EXPECT_TRUE(before.str().find("[int]") == std::string::npos);

    EXPECT_EQ(whyNot([&] { query(4); }), "");
    std::ostringstream after;
    client.show(after);
    EXPECT_TRUE(after.str().find("[int]") != std::string::npos);
  }
}

TEST_UNAUTHENTICATED(Net, aPartialHandshakeDoesNotStallTheServer) {
  // the version word used to be read in the accept handler with a blocking
  // read, on the shared event loop: a peer that connected and sent fewer than
  // four bytes stopped that loop until it went away, and every other listener
  // in the process waited with it. Accepting a connection says nothing about
  // the peer having sent anything yet.
  int fd = connectSocket("localhost", testServerPort());
  uint16_t half = 0;
  EXPECT_EQ(::send(fd, &half, sizeof(half), 0), ssize_t(sizeof(half)));

  // the server keeps serving everyone else while that peer says nothing more
  {
    SyncClient c("localhost", testServerPort());
    EXPECT_EQ(c.add(1, 2), 3);
  }

  // and the half-spoken peer is still connected, not dropped: a read of its
  // socket times out rather than seeing the orderly EOF a rejected peer gets
  struct timeval tv;
  tv.tv_sec  = 1;
  tv.tv_usec = 0;
  ::setsockopt(fd, SOL_SOCKET, SO_RCVTIMEO, &tv, sizeof(tv));
  char b = 0;
  EXPECT_EQ(::recv(fd, &b, 1, 0), ssize_t(-1));

  // when the rest of its version word arrives, it is served like any other
  uint16_t rest = 0x0001; // completing 00 00 01 00
  EXPECT_EQ(::send(fd, &rest, sizeof(rest), 0), ssize_t(sizeof(rest)));

  {
    SyncClient c("localhost", testServerPort());
    EXPECT_EQ(c.add(2, 3), 5);
  }
  ::close(fd);
}

TEST_UNAUTHENTICATED(Net, aPartialRequestDoesNotStallTheServer) {
  // completing the handshake and then sending only part of a request used to
  // wedge the loop just as an incomplete handshake did: the request fields
  // (the command byte, then the eid / expression / type payloads) were read
  // with blocking fdreads on the shared event loop, so a peer that sent one
  // command byte and stopped parked every other connection until it gave up
  // (STRFR-434002, the "identical-effect" variant the finding itself called
  // out). The request bytes are now accumulated without blocking and a request
  // is acted on only once it has fully arrived.
  int fd = connectSocket("localhost", testServerPort());

  // a complete handshake, so the connection is past the version word and into
  // the request phase
  fdwrite(fd, static_cast<uint32_t>(0x00010000));

  // one command byte (0 == prepare a lexical expression) and then nothing more:
  // the server is now waiting for the rest of a request that never comes
  uint8_t cmd = 0;
  EXPECT_EQ(::send(fd, &cmd, sizeof(cmd), 0), ssize_t(sizeof(cmd)));

  // the server keeps serving everyone else while that peer says nothing more
  {
    SyncClient c("localhost", testServerPort());
    EXPECT_EQ(c.add(1, 2), 3);
  }
  {
    SyncClient c("localhost", testServerPort());
    EXPECT_EQ(c.add(4, 5), 9);
  }

  ::close(fd);
}
// net.C's knob for these tests, in no header: how many invocations may wait
// suspended for their arguments on one event loop. Returns what it was.
namespace hobbes {
size_t setNetREPLMaxSuspendedInvocations(size_t);
size_t setNetREPLMaxBufferedInput(size_t);
bool   setNetREPLDirectInvocations(bool);
}

namespace {
// what the server has been asked to note, in the order it was asked
std::mutex       notedMtx;
std::vector<int> noted;

void netTestNote(int x) {
  std::lock_guard<std::mutex> lk(notedMtx);
  noted.push_back(x);
}

std::vector<int> notedSoFar() {
  std::lock_guard<std::mutex> lk(notedMtx);
  return noted;
}

// the test server, with netTestNote bound for its peers to call
int testNotingServerPort() {
  static std::once_flag bound;
  std::call_once(bound, [] { c().bind("netTestNote", &netTestNote); });
  return testServerPort();
}

// eids follow declaration order from 1: echo is 1, upTo is 2, note is 3,
// countOf is 4, sumOf is 5, echoAll is 6.
// int64_t rather than long: it is the 64-bit type with a codec on every
// platform (on macOS it is long long, and long has none)
DEFINE_NET_CLIENT(
    PayloadClient, (echo, std::string(std::string), "\\s.s"),
    (upTo, std::vector<int64_t>(int64_t), "\\n.[0L..n]"),
    (note, void(int), "netTestNote"),
    (countOf, int64_t(std::vector<std::string>), "\\xs.size(xs)"),
    (sumOf, int64_t(std::vector<int64_t>), "\\xs.sum(xs)"),
    (echoAll, std::vector<std::string>(std::vector<std::string>), "\\xs.xs"));

const uint32_t echoExprID    = 1;
const uint32_t upToExprID    = 2;
const uint32_t noteExprID    = 3;
const uint32_t countOfExprID = 4;
const uint32_t sumOfExprID   = 5;
const uint32_t echoAllExprID = 6;

std::string invocationOf(uint32_t eid, const std::string& arg) {
  std::string wire(1, static_cast<char>(HNET_CMD_INVOKE));
  wire.append(reinterpret_cast<const char*>(&eid), sizeof(eid));
  wire.append(arg);
  return wire;
}

std::string encodedString(const std::string& s) {
  const size_t n = s.size();
  return std::string(reinterpret_cast<const char*>(&n), sizeof(n)) + s;
}

std::string encodedInt(int x) {
  return std::string(reinterpret_cast<const char*>(&x), sizeof(x));
}

std::string encodedSize(size_t n) {
  return std::string(reinterpret_cast<const char*>(&n), sizeof(n));
}

std::string encodedInt64(int64_t x) {
  return std::string(reinterpret_cast<const char*>(&x), sizeof(x));
}

// a raw-socket write in these tests must fail rather than hang the suite if
// the server ever stops taking what it is sent (see withReceiveTimeout)
int withIOTimeouts(int fd) {
  struct timeval tv;
  tv.tv_sec  = 20;
  tv.tv_usec = 0;
  ::setsockopt(fd, SOL_SOCKET, SO_SNDTIMEO, &tv, sizeof(tv));
  ::setsockopt(fd, SOL_SOCKET, SO_RCVTIMEO, &tv, sizeof(tv));
#if defined(SO_NOSIGPIPE)
  int on = 1;
  ::setsockopt(fd, SOL_SOCKET, SO_NOSIGPIPE, &on, sizeof(on));
#endif
  return fd;
}

// a connection to the test server that has those from the start, so that a
// client's own handshake and prepares cannot hang either
int timedConnection(int port) {
  return withIOTimeouts(hobbes::net::makeConnection("localhost", static_cast<size_t>(port)));
}

bool sendAll(int fd, const std::string& x) {
#if defined(MSG_NOSIGNAL)
  const int flags = MSG_NOSIGNAL;
#else
  const int flags = 0;
#endif
  size_t i = 0;
  while (i < x.size()) {
    ssize_t r = ::send(fd, x.data() + i, x.size() - i, flags);
    if (r <= 0) return false;
    i += static_cast<size_t>(r);
  }
  return true;
}

// wait, but not forever, for the server to have noted 'n' things
bool waitForNoted(size_t n, int seconds) {
  const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(seconds);
  while (notedSoFar().size() < n) {
    if (std::chrono::steady_clock::now() > deadline) {
      return false;
    }
    std::this_thread::sleep_for(std::chrono::milliseconds(5));
  }
  return true;
}

// the reply to an upTo(n) invocation
bool readUpToReply(int fd, int64_t n) {
  size_t len = 0;
  fdread(fd, reinterpret_cast<char*>(&len), sizeof(len));
  if (len != static_cast<size_t>(n + 1)) {
    return false;
  }
  std::vector<int64_t> xs(len);
  fdread(fd, reinterpret_cast<char*>(xs.data()), len * sizeof(int64_t));
  return xs.front() == 0 && xs.back() == n;
}

// one exchange with a separate client, timed: the server answering it at all
// while another peer is stuck mid-request is the point
long msToServeAnotherClient(SyncClient& other, int x) {
  auto t0 = std::chrono::steady_clock::now();
  EXPECT_EQ(other.add(x, 1), x + 1);
  return static_cast<long>(std::chrono::duration_cast<std::chrono::milliseconds>(
      std::chrono::steady_clock::now() - t0).count());
}
}

TEST_UNAUTHENTICATED(Net, aPartialInvocationArgumentDoesNotStallTheServer) {
  // the command byte and eid of an invocation were read without blocking, but
  // its argument was then decoded by the compiled call straight off the
  // socket, on the shared event loop: a peer that sent an invocation and only
  // part of its argument parked every other connection in read() until it
  // gave up (STRFR-434002). The argument is now decoded from what has arrived,
  // waiting -- off the loop -- for the rest.
  SyncClient other(timedConnection(testServerPort()));
  PayloadClient p(timedConnection(testNotingServerPort()));
  int fd = withIOTimeouts(p.fd());

  // far longer than one read (64KB), and than all the reads of one wake-up
  // (4MB), so it is buffered over many wake-ups. (Its decode stops only once:
  // a string says how long it is, and is waited for whole. See
  // anArgumentOfUnknownLengthIsDecodedAsItArrives for one that stops and
  // resumes many times.) Its echo is more than a socket takes in one write, so
  // the reply goes out in pieces too
  std::string arg(6000000, 'q');
  for (size_t i = 0; i < arg.size(); i += 4099) {
    arg[i] = static_cast<char>('a' + (i % 26)); // a misplaced piece would show
  }
  const std::string wire = invocationOf(echoExprID, encodedString(arg));

  size_t sent = 0;
  auto sendThrough = [&](size_t upTo) {
    EXPECT_TRUE(sendAll(fd, wire.substr(sent, upTo - sent)));
    sent = upTo;
    EXPECT_TRUE(msToServeAnotherClient(other, static_cast<int>(sent)) < 5000);
  };
  sendThrough(3);                                  // part of the eid
  sendThrough(1 + sizeof(uint32_t) + 3);           // part of the string's length
  sendThrough(1 + sizeof(uint32_t) + sizeof(size_t) + 70000); // some of the string
  for (size_t i = 0; i < 5; ++i) {
    sendThrough(sent + 1);                         // a byte at a time
  }
  sendThrough(wire.size() - 1);                    // all but the last byte

  // and once it has all arrived, the invocation is answered like any other
  EXPECT_TRUE(sendAll(fd, wire.substr(sent)));
  std::string reply;
  fdread(fd, &reply);
  EXPECT_EQ(reply.size(), arg.size());
  EXPECT_TRUE(reply == arg);

  // the connection is in step afterwards, for an invocation that arrives whole
  EXPECT_EQ(p.echo("again"), "again");
}

TEST_UNAUTHENTICATED(Net, aPeerLeavingMidArgumentDoesNotDisturbTheServer) {
  // the decode of an argument that never finishes is abandoned when its peer
  // goes, and nothing of it is left behind to run or to hold the loop
  SyncClient other(timedConnection(testServerPort()));
  for (size_t i = 0; i < 3; ++i) {
    PayloadClient p(timedConnection(testNotingServerPort()));
    // half of it: an invocation with a stack to wait on, though its decode
    // has not begun on it (a string is waited for whole; for one that has,
    // see aPeerLeavingMidDecodeDoesNotDisturbTheServer)
    std::string wire = invocationOf(echoExprID, encodedString(std::string(1000000, 'z')));
    EXPECT_TRUE(sendAll(withIOTimeouts(p.fd()), wire.substr(0, 500000)));
    EXPECT_TRUE(msToServeAnotherClient(other, static_cast<int>(i)) < 5000);
  }
  EXPECT_TRUE(msToServeAnotherClient(other, 42) < 5000);
  PayloadClient p(timedConnection(testNotingServerPort()));
  EXPECT_EQ(p.echo("after"), "after");
}

namespace {
// An argument that does not say how long it is: an array of strings, each
// of which does, but only once the decode has reached it. '*cuts' are places
// to split what is sent, one in the middle of each string, so that a decode
// fed a piece at a time has to stop within every one of them.
std::vector<std::string> stringsOfManyLengths() {
  std::vector<std::string> xs;
  for (size_t i = 0; i < 12; ++i) {
    xs.push_back(std::string(1000 + 37 * i, static_cast<char>('a' + i)));
  }
  return xs;
}
std::string echoAllWire(const std::vector<std::string>& xs, std::vector<size_t>* cuts) {
  std::string wire = invocationOf(echoAllExprID, encodedSize(xs.size()));
  for (const auto& x : xs) {
    cuts->push_back(wire.size() + sizeof(size_t) + x.size() / 2);
    wire += encodedString(x);
  }
  return wire;
}
}

TEST_UNAUTHENTICATED(Net, anArgumentOfUnknownLengthIsDecodedAsItArrives) {
  // with a stack to wait on, an argument whose length cannot be told ahead is
  // decoded as far as its bytes go, and the decode waits where it stopped --
  // within a string, here, a dozen times over -- to carry on when more is in
  SyncClient other(timedConnection(testServerPort()));
  PayloadClient p(timedConnection(testNotingServerPort()));

  const std::vector<std::string> xs = stringsOfManyLengths();
  std::vector<size_t> cuts;
  const std::string wire = echoAllWire(xs, &cuts);

  // the exchange with 'other' after each piece gives the server every chance
  // to have taken it before the next is sent (it is answered just the same
  // if it has not)
  size_t sent = 0;
  for (size_t cut : cuts) {
    EXPECT_TRUE(sendAll(p.fd(), wire.substr(sent, cut - sent)));
    sent = cut;
    EXPECT_TRUE(msToServeAnotherClient(other, static_cast<int>(sent)) < 5000);
  }
  EXPECT_TRUE(sendAll(p.fd(), wire.substr(sent)));

  size_t n = 0;
  fdread(p.fd(), reinterpret_cast<char*>(&n), sizeof(n));
  EXPECT_EQ(n, xs.size());
  bool same = n == xs.size();
  for (size_t i = 0; same && i < n; ++i) {
    std::string x;
    fdread(p.fd(), &x);
    same = x == xs[i];
  }
  EXPECT_TRUE(same);
  EXPECT_EQ(p.echo("in step"), "in step");
}

TEST_UNAUTHENTICATED(Net, aPeerLeavingMidDecodeDoesNotDisturbTheServer) {
  // ... and a peer that goes while its decode waits like that has the decode
  // given up where it stopped, on its own stack, and the stack given back
  SyncClient other(timedConnection(testServerPort()));

  const std::vector<std::string> xs = stringsOfManyLengths();
  std::vector<size_t> cuts;
  const std::string wire = echoAllWire(xs, &cuts);

  for (size_t i = 0; i < 3; ++i) {
    PayloadClient p(timedConnection(testNotingServerPort()));
    size_t sent = 0;
    for (size_t c = 0; c < 4; ++c) {
      EXPECT_TRUE(sendAll(p.fd(), wire.substr(sent, cuts[c] - sent)));
      sent = cuts[c];
      EXPECT_TRUE(msToServeAnotherClient(other, static_cast<int>(sent)) < 5000);
    }
  }
  EXPECT_TRUE(msToServeAnotherClient(other, 42) < 5000);
  PayloadClient p(timedConnection(testNotingServerPort()));
  const std::vector<std::string> after = {"after", "that"};
  EXPECT_EQ(p.echoAll(after), after);
}

TEST_UNAUTHENTICATED(Net, aPeerThatDoesNotReadItsRepliesDoesNotStallTheServer) {
  // replies went out with blocking sends, bounded only by a 10s SO_SNDTIMEO
  // per send: a peer that asked for large results and never read them held
  // the shared event loop in send() that long each time (STRFR-434002).
  // Replies are now queued and sent as the peer takes them.
  SyncClient other(timedConnection(testServerPort()));
  PayloadClient p(timedConnection(testNotingServerPort()));
  int fd = withReceiveTimeout(p.fd());

  // each reply is about 16MB, far more than the socket buffers between us
  const int64_t n = 2000000;
  for (size_t i = 0; i < 4; ++i) {
    EXPECT_TRUE(sendAll(fd, invocationOf(upToExprID, encodedInt64(n))));
  }

  for (int i = 0; i < 3; ++i) {
    EXPECT_TRUE(msToServeAnotherClient(other, i) < 5000);
  }

  // the peer that was not reading is still served, in order, once it reads
  for (size_t i = 0; i < 2; ++i) {
    EXPECT_TRUE(readUpToReply(fd, n));
  }

  // and it leaves with replies still queued for it, which the server must
  // survive trying to write
}

TEST_UNAUTHENTICATED(Net, requestsSentBeforeAPeerClosesAreStillServed) {
  // a peer that sends invocations which return nothing and then closes has
  // done all it meant to. The end of its input used to be taken as the end of
  // the connection as soon as it was seen, with whatever requests had already
  // been received and not yet acted on thrown away.
  const size_t before = notedSoFar().size();
  const int    count  = 500;
  {
    PayloadClient p(timedConnection(testNotingServerPort()));
    std::string wire;
    for (int i = 0; i < count; ++i) {
      wire += invocationOf(noteExprID, encodedInt(i));
    }
    // and part of one more, which is never finished and must not run
    wire += invocationOf(noteExprID, encodedInt(-1)).substr(0, 7);
    EXPECT_TRUE(sendAll(withIOTimeouts(p.fd()), wire));
  } // closed, with every request probably still unread by the server

  EXPECT_TRUE(waitForNoted(before + count, 20));

  // served by a later exchange on another connection, so anything the server
  // was still going to do for the closed one has been done
  PayloadClient q(timedConnection(testNotingServerPort()));
  withIOTimeouts(q.fd());
  EXPECT_EQ(q.echo("sync"), "sync");

  const std::vector<int> got = notedSoFar();
  EXPECT_EQ(got.size(), before + count);
  bool inOrder = got.size() == before + count;
  for (int i = 0; inOrder && i < count; ++i) {
    inOrder = got[before + static_cast<size_t>(i)] == i;
  }
  EXPECT_TRUE(inOrder);
}

TEST_UNAUTHENTICATED(Net, aPeerThatHalfClosesGetsEveryReply) {
  // the same, for a peer that sends its requests, shuts down its sending side
  // and then reads: every reply comes back, in order, and then the end of the
  // stream. One reply in the middle is far larger than the socket buffers, so
  // the peer has long finished sending while the server still has that reply
  // to get out and the requests behind it to act on.
  PayloadClient p(timedConnection(testNotingServerPort()));
  int fd = withIOTimeouts(p.fd());

  const int64_t n     = 2000000;
  const int     count = 40;
  std::string wire;
  for (int i = 0; i < count; ++i) {
    wire += invocationOf(echoExprID, encodedString("before " + std::to_string(i)));
  }
  wire += invocationOf(upToExprID, encodedInt64(n));
  for (int i = 0; i < count; ++i) {
    wire += invocationOf(echoExprID, encodedString("after " + std::to_string(i)));
  }
  EXPECT_TRUE(sendAll(fd, wire));
  EXPECT_EQ(::shutdown(fd, SHUT_WR), 0);

  bool inOrder = true;
  for (int i = 0; i < count; ++i) {
    std::string reply;
    fdread(fd, &reply);
    inOrder = inOrder && reply == "before " + std::to_string(i);
  }
  EXPECT_TRUE(inOrder);
  EXPECT_TRUE(readUpToReply(fd, n));
  for (int i = 0; i < count; ++i) {
    std::string reply;
    fdread(fd, &reply);
    inOrder = inOrder && reply == "after " + std::to_string(i);
  }
  EXPECT_TRUE(inOrder);

  // and with nothing left to do for it, the server closes its side
  char b = 0;
  EXPECT_EQ(::recv(fd, &b, 1, 0), ssize_t(0));
}

TEST_UNAUTHENTICATED(Net, manyPipelinedRequestsAreServedInOrder) {
  // many small requests sent in one go: each used to shift everything behind
  // it down the connection's buffer, and all of them were read into memory
  // before the first was acted on. Requests with replies are mixed in, read as
  // they come, so the connection is also in step throughout.
  const size_t before = notedSoFar().size();
  PayloadClient p(timedConnection(testNotingServerPort()));
  int fd = withIOTimeouts(p.fd());

  const auto t0 = std::chrono::steady_clock::now();
  const int rounds   = 20;
  const int perRound = 1000;
  for (int r = 0; r < rounds; ++r) {
    std::string wire;
    for (int i = 0; i < perRound; ++i) {
      wire += invocationOf(noteExprID, encodedInt(r * perRound + i));
    }
    wire += invocationOf(echoExprID, encodedString("round " + std::to_string(r)));
    EXPECT_TRUE(sendAll(fd, wire));
  }
  bool inOrder = true;
  for (int r = 0; r < rounds; ++r) {
    std::string reply;
    fdread(fd, &reply);
    inOrder = inOrder && reply == "round " + std::to_string(r);
  }
  EXPECT_TRUE(inOrder);
  const auto ms = std::chrono::duration_cast<std::chrono::milliseconds>(std::chrono::steady_clock::now() - t0).count();
  EXPECT_TRUE(ms < 30000);

  // the last reply follows the last note, so they have all been made
  const std::vector<int> got = notedSoFar();
  const size_t total = static_cast<size_t>(rounds) * static_cast<size_t>(perRound);
  EXPECT_EQ(got.size(), before + total);
  inOrder = got.size() == before + total;
  for (size_t i = 0; inOrder && i < total; ++i) {
    inOrder = got[before + i] == static_cast<int>(i);
  }
  EXPECT_TRUE(inOrder);
}

namespace {
// for as long as one of these is in scope
struct SuspendedInvocationCap {
  explicit SuspendedInvocationCap(size_t n) : was(hobbes::setNetREPLMaxSuspendedInvocations(n)) { }
  ~SuspendedInvocationCap() { hobbes::setNetREPLMaxSuspendedInvocations(this->was); }
  SuspendedInvocationCap(const SuspendedInvocationCap&) = delete;
  SuspendedInvocationCap& operator=(const SuspendedInvocationCap&) = delete;
  size_t was;
};

// true if the server has closed this connection (and nothing else is left on
// it to read); false if it has not within the socket's receive timeout
bool closedByServer(int fd) {
  char b = 0;
  return ::recv(fd, &b, 1, 0) == 0;
}
}

TEST_UNAUTHENTICATED(Net, moreWaitingInvocationsThanStacks) {
  // an invocation whose argument has not all arrived waits on a stack of its
  // own, and there are only so many of those. One that finds none free was
  // dropped; now none is, and each is answered once its argument is complete
  // -- with a stack or without, in whatever order they are completed.
  SuspendedInvocationCap cap(2);
  SyncClient other(timedConnection(testServerPort()));

  const std::string arg(300000, 'f');
  const std::string wire = invocationOf(echoExprID, encodedString(arg));
  const size_t      part = 100000;

  // three times as many part-sent arguments as there are stacks
  std::vector<std::unique_ptr<PayloadClient>> ps;
  for (int i = 0; i < 6; ++i) {
    ps.emplace_back(new PayloadClient(timedConnection(testNotingServerPort())));
    EXPECT_TRUE(sendAll(ps.back()->fd(), wire.substr(0, part)));
    EXPECT_TRUE(msToServeAnotherClient(other, i) < 5000);
  }
  auto finish = [&](size_t i) { return sendAll(ps[i]->fd(), wire.substr(part)); };
  auto answered = [&](size_t i) {
    std::string reply;
    fdread(ps[i]->fd(), &reply); // throws, failing the test, if it never comes
    return reply == arg;
  };

  // one peer leaves; the others are finished last-come first
  ps[1].reset();
  for (size_t i : {size_t(5), size_t(4), size_t(0), size_t(3), size_t(2)}) {
    EXPECT_TRUE(finish(i));
    EXPECT_TRUE(answered(i));
    EXPECT_TRUE(msToServeAnotherClient(other, 10 + static_cast<int>(i)) < 5000);
  }

  // and every one of them is still in step
  for (size_t i : {size_t(0), size_t(2), size_t(3), size_t(4), size_t(5)}) {
    EXPECT_EQ(ps[i]->echo("in step"), "in step");
  }
}

namespace {
// for as long as one of these is in scope
struct BufferedInputCap {
  explicit BufferedInputCap(size_t n) : was(hobbes::setNetREPLMaxBufferedInput(n)) { }
  ~BufferedInputCap() { hobbes::setNetREPLMaxBufferedInput(this->was); }
  BufferedInputCap(const BufferedInputCap&) = delete;
  BufferedInputCap& operator=(const BufferedInputCap&) = delete;
  size_t was;
};
struct NoDirectInvocations {
  NoDirectInvocations() : was(hobbes::setNetREPLDirectInvocations(false)) { }
  ~NoDirectInvocations() { hobbes::setNetREPLDirectInvocations(this->was); }
  NoDirectInvocations(const NoDirectInvocations&) = delete;
  NoDirectInvocations& operator=(const NoDirectInvocations&) = delete;
  bool was;
};

// An invocation that takes a stack and keeps it: part of its argument is
// sent, and the rest not until finishHeld. The server has answered 'other'
// twice since those bytes were there to be read by the time this returns, so
// it has been through its loop and has them.
const size_t heldSize = 1000;
std::string heldWire() {
  return invocationOf(echoExprID, encodedString(std::string(heldSize, 'h')));
}
void holdAStack(PayloadClient& holder, SyncClient& other) {
  EXPECT_TRUE(sendAll(holder.fd(), heldWire().substr(0, 100)));
  EXPECT_TRUE(msToServeAnotherClient(other, 100) < 5000);
  EXPECT_TRUE(msToServeAnotherClient(other, 101) < 5000);
}
bool finishHeld(PayloadClient& holder) {
  if (!sendAll(holder.fd(), heldWire().substr(100))) {
    return false;
  }
  std::string reply;
  fdread(holder.fd(), &reply);
  return reply == std::string(heldSize, 'h');
}

// With direct invocations off and every stack held, no invocation is served,
// another client's included: what shows the loop is still serving is that a
// new client is let in and has its expressions prepared.
bool serverTakesANewClient() {
  SyncClient probe(timedConnection(testServerPort())); // throws if it is not
  return probe.fd() >= 0;
}

// true if nothing arrives on this connection, and it is not closed, for this long
bool nothingToReadFor(int fd, int ms) {
  struct pollfd p;
  p.fd      = fd;
  p.events  = POLLIN;
  p.revents = 0;
  return ::poll(&p, 1, ms) == 0;
}

// true if the server has dropped this connection, whatever was left unread
// on either side of it; false if it has not within the socket's receive timeout
bool droppedByServer(int fd) {
  char b[4096];
  for (;;) {
    ssize_t r = ::recv(fd, b, sizeof(b), 0);
    if (r == 0) {
      return true;
    } else if (r < 0 && errno != EINTR) {
      return errno != EAGAIN && errno != EWOULDBLOCK;
    }
  }
}
}

TEST_UNAUTHENTICATED(Net, aWaitingInvocationIsGivenAStackThatComesFree) {
  // a connection waiting for a stack has sent all it has to say, so nothing
  // on its socket will have the loop call it again: when a stack comes free,
  // it has to be found and served by the server. (An invocation that is all
  // there is served without a stack, which would hide that; it is turned off
  // here.)
  SuspendedInvocationCap cap(1);
  SyncClient other(timedConnection(testServerPort()));

  PayloadClient holder(timedConnection(testNotingServerPort()));
  holdAStack(holder, other);
  NoDirectInvocations noDirect;

  // more of them than are served in one go when the stack comes free
  const size_t waiting = 24;
  std::vector<std::unique_ptr<PayloadClient>> ps;
  for (size_t i = 0; i < waiting; ++i) {
    ps.emplace_back(new PayloadClient(timedConnection(testNotingServerPort())));
    EXPECT_TRUE(sendAll(ps.back()->fd(), invocationOf(echoExprID, encodedString("waiter " + std::to_string(i)))));
  }
  EXPECT_TRUE(serverTakesANewClient());

  // not one is answered while the only stack is held ...
  bool quiet = true;
  for (size_t i = 0; i < waiting; ++i) {
    quiet = quiet && nothingToReadFor(ps[i]->fd(), i == 0 ? 1500 : 0);
  }
  EXPECT_TRUE(quiet);
  EXPECT_TRUE(serverTakesANewClient());

  // ... and every one is once it is given up, having sent nothing more
  EXPECT_TRUE(finishHeld(holder));
  bool allAnswered = true;
  for (size_t i = 0; i < waiting; ++i) {
    std::string reply;
    fdread(ps[i]->fd(), &reply);
    allAnswered = allAnswered && reply == "waiter " + std::to_string(i);
  }
  EXPECT_TRUE(allAnswered);
  EXPECT_TRUE(msToServeAnotherClient(other, 3) < 5000);
}

TEST_UNAUTHENTICATED(Net, aWaitingInvocationInManyPiecesIsServedOnceItIsWhole) {
  // with no stack to wait on, an argument is decoded from its start again as
  // it arrives, and so not for every piece of it. That must not leave one
  // that has all arrived undecoded: a string says how long it is, and is
  // decoded when that much is there -- however many pieces it came in, and
  // with the only stack still held.
  SuspendedInvocationCap cap(1);
  SyncClient other(timedConnection(testServerPort()));

  PayloadClient holder(timedConnection(testNotingServerPort()));
  holdAStack(holder, other);

  std::string arg(300000, 'm');
  for (size_t i = 0; i < arg.size(); i += 1009) {
    arg[i] = static_cast<char>('a' + (i % 26));
  }
  const std::string wire = invocationOf(echoExprID, encodedString(arg));

  PayloadClient p(timedConnection(testNotingServerPort()));
  int nodelay = 1;
  ::setsockopt(p.fd(), IPPROTO_TCP, TCP_NODELAY, &nodelay, sizeof(nodelay));
  const size_t piece = 8000;
  for (size_t sent = 0; sent < wire.size(); sent += piece) {
    EXPECT_TRUE(sendAll(p.fd(), wire.substr(sent, piece)));
    std::this_thread::sleep_for(std::chrono::milliseconds(2));
  }

  std::string reply;
  fdread(p.fd(), &reply); // throws, failing the test, if it never comes
  EXPECT_TRUE(reply == arg);
  EXPECT_TRUE(msToServeAnotherClient(other, 1) < 5000);

  // the same for an argument of several such parts, sent a part at a time
  const std::vector<std::string> xs = {std::string(50000, 'a'), "", std::string(70000, 'b'), "c"};
  std::string parts = encodedSize(xs.size());
  EXPECT_TRUE(sendAll(p.fd(), invocationOf(countOfExprID, parts)));
  for (const auto& x : xs) {
    std::this_thread::sleep_for(std::chrono::milliseconds(2));
    EXPECT_TRUE(sendAll(p.fd(), encodedString(x)));
  }
  int64_t n = 0;
  fdread(p.fd(), reinterpret_cast<char*>(&n), sizeof(n));
  EXPECT_EQ(n, static_cast<int64_t>(xs.size()));

  // and for elements of more than a byte each, in pieces that split them
  const int64_t count = 30000;
  std::string longs = encodedSize(static_cast<size_t>(count));
  for (int64_t i = 1; i <= count; ++i) {
    longs += encodedInt64(i);
  }
  const std::string sumWire = invocationOf(sumOfExprID, longs);
  for (size_t sent = 0; sent < sumWire.size(); sent += 7001) {
    EXPECT_TRUE(sendAll(p.fd(), sumWire.substr(sent, 7001)));
    std::this_thread::sleep_for(std::chrono::milliseconds(2));
  }
  int64_t sum = 0;
  fdread(p.fd(), reinterpret_cast<char*>(&sum), sizeof(sum));
  EXPECT_EQ(sum, count * (count + 1) / 2);

  EXPECT_TRUE(finishHeld(holder));
  EXPECT_EQ(p.echo("in step"), "in step");
}

TEST_UNAUTHENTICATED(Net, aWaitingInvocationThatFillsItsBufferIsSettledThere) {
  // a connection waiting for a stack reads on, as its invocation is not known
  // to be whole, up to the most that may be buffered. There it was left,
  // unread, until it had a stack: asking the loop for nothing, so that its
  // peer could go unnoticed -- or, if it reset the connection, be reported on
  // every pass of the loop (on Linux) with nothing done about it. Now what is
  // buffered is decoded there and then, and the connection served or dropped.
  SuspendedInvocationCap cap(1);
  BufferedInputCap       inputCap(256 * 1024);
  SyncClient other(timedConnection(testServerPort()));

  PayloadClient holder(timedConnection(testNotingServerPort()));
  holdAStack(holder, other);
  NoDirectInvocations noDirect;

  // whole invocations, more of them than may be buffered: the first is there
  // in full when the buffer fills, and is answered with the stack still held
  {
    const std::string arg(100000, 'w');
    PayloadClient p(timedConnection(testNotingServerPort()));
    std::string wire;
    for (size_t i = 0; i < 5; ++i) {
      wire += invocationOf(echoExprID, encodedString(arg));
    }
    EXPECT_TRUE(sendAll(p.fd(), wire));
    std::string reply;
    fdread(p.fd(), &reply);
    EXPECT_TRUE(reply == arg);
    EXPECT_TRUE(serverTakesANewClient());
  }

  // one invocation larger than may be buffered: dropped, as it would be if
  // it had a stack, rather than held
  PayloadClient q(timedConnection(testNotingServerPort()));
  const std::string tooBig = invocationOf(echoExprID, encodedSize(1000000) + std::string(600000, 'x'));
  sendAll(q.fd(), tooBig); // which may fail, as the server goes part-way through
  EXPECT_TRUE(droppedByServer(q.fd()));
  EXPECT_TRUE(serverTakesANewClient());

  EXPECT_TRUE(finishHeld(holder));
  EXPECT_EQ(holder.echo("in step"), "in step");
  EXPECT_TRUE(msToServeAnotherClient(other, 1) < 5000);
}

TEST_UNAUTHENTICATED(Net, aWaitingInvocationSentInSliversIsStillServed) {
  // an array of strings does not say how long it is, only how many: with no
  // stack to wait on, the work of decoding it again as its pieces arrive is
  // bounded, so it may or may not be decoded on arrival -- and is answered
  // either way once a stack is free
  SuspendedInvocationCap cap(1);
  SyncClient other(timedConnection(testServerPort()));

  PayloadClient holder(timedConnection(testNotingServerPort()));
  holdAStack(holder, other);

  // 40000 one-byte strings, the first 3000 bytes of them a byte at a time
  std::vector<std::string> xs(40000, "x");
  std::string arg = encodedSize(xs.size());
  for (const auto& x : xs) {
    arg += encodedString(x);
  }
  const std::string wire = invocationOf(countOfExprID, arg);

  PayloadClient p(timedConnection(testNotingServerPort()));
  int fd = p.fd();
  size_t sent = 0;
  for (; sent < 3000; ++sent) {
    EXPECT_TRUE(sendAll(fd, wire.substr(sent, 1)));
  }
  EXPECT_TRUE(msToServeAnotherClient(other, 1) < 5000);
  EXPECT_TRUE(sendAll(fd, wire.substr(sent)));
  EXPECT_TRUE(msToServeAnotherClient(other, 2) < 5000);

  EXPECT_TRUE(finishHeld(holder));

  int64_t n = 0;
  fdread(fd, reinterpret_cast<char*>(&n), sizeof(n));
  EXPECT_EQ(n, static_cast<int64_t>(xs.size()));
}

TEST_UNAUTHENTICATED(Net, aMalformedArgumentDropsOnlyItsConnection) {
  // an array length no array can have stops the decode of an argument. It
  // did so with an exception thrown through the compiled invocation, which
  // cannot be unwound on every platform: on macOS it ended the process.
  SyncClient other(timedConnection(testServerPort()));

  // found by an invocation run on what has arrived ...
  {
    PayloadClient p(timedConnection(testNotingServerPort()));
    int fd = withIOTimeouts(p.fd());
    EXPECT_TRUE(sendAll(fd, invocationOf(echoExprID, encodedSize(static_cast<size_t>(-1)))));
    EXPECT_TRUE(closedByServer(fd));
    EXPECT_TRUE(msToServeAnotherClient(other, 1) < 5000);
  }
  {
    PayloadClient p(timedConnection(testNotingServerPort()));
    int fd = withIOTimeouts(p.fd());
    EXPECT_TRUE(sendAll(fd, invocationOf(echoExprID, encodedSize(static_cast<size_t>(1) << 40))));
    EXPECT_TRUE(closedByServer(fd));
    EXPECT_TRUE(msToServeAnotherClient(other, 2) < 5000);
  }

  // ... and by one suspended part-way through its argument
  {
    PayloadClient p(timedConnection(testNotingServerPort()));
    int fd = withIOTimeouts(p.fd());
    // (the decode starts on its stack when the second piece is in, and waits
    // there for the rest of "three"; the third piece brings the bad length)
    EXPECT_TRUE(sendAll(fd, invocationOf(countOfExprID, encodedSize(3) + encodedString("one"))));
    EXPECT_TRUE(msToServeAnotherClient(other, 3) < 5000);
    EXPECT_TRUE(sendAll(fd, encodedString("three").substr(0, sizeof(size_t) + 2)));
    EXPECT_TRUE(msToServeAnotherClient(other, 4) < 5000);
    EXPECT_TRUE(sendAll(fd, encodedString("three").substr(sizeof(size_t) + 2) + encodedSize(static_cast<size_t>(-1))));
    EXPECT_TRUE(closedByServer(fd));
    EXPECT_TRUE(msToServeAnotherClient(other, 5) < 5000);
  }

  PayloadClient q(timedConnection(testNotingServerPort()));
  withIOTimeouts(q.fd());
  EXPECT_EQ(q.countOf({"a", "b", "c"}), int64_t(3));
}

TEST_UNAUTHENTICATED(Net, manyPreparesOnOneConnectionAreAllAnswered) {
  // each prepare's reply is queued, and the type memo is compacted (under the
  // compiler lock) only once that reply has gone. Sent all at once, accepted
  // and refused alike, every one is answered in full and in order, and the
  // connection and the server are in step afterwards.
  SyncClient other(timedConnection(testServerPort()));
  PayloadClient p(timedConnection(testNotingServerPort()));
  int fd = withIOTimeouts(p.fd());

  auto encodedBytes = [](const hobbes::net::bytes& x) {
    return encodedSize(x.size()) + std::string(x.begin(), x.end());
  };
  const std::string intys = encodedBytes(hobbes::net::RPCTyDef<int(int, int)>::inputType());
  const std::string outty = encodedBytes(hobbes::net::RPCTyDef<int(int, int)>::outputType());

  const uint32_t firstID = 100;
  const int      count   = 40;
  auto refused = [](int i) { return i % 5 == 3; };
  std::string wire;
  for (int i = 0; i < count; ++i) {
    const uint32_t eid = firstID + static_cast<uint32_t>(i);
    const std::string expr =
      refused(i) ? "\\x y.netTestNoSuchFunction(x, y)" : "\\x y.x+y+" + std::to_string(i);
    wire += std::string(1, static_cast<char>(HNET_CMD_DEFEXPR));
    wire += std::string(reinterpret_cast<const char*>(&eid), sizeof(eid));
    wire += encodedString(expr) + intys + outty;
  }
  EXPECT_TRUE(sendAll(fd, wire));

  bool asExpected = true;
  for (int i = 0; i < count; ++i) {
    uint8_t status = 2;
    fdread(fd, &status);
    if (refused(i)) {
      std::string why;
      fdread(fd, &why);
      asExpected = asExpected && status == 0 && !why.empty();
    } else {
      asExpected = asExpected && status == 1;
    }
  }
  EXPECT_TRUE(asExpected);
  EXPECT_TRUE(msToServeAnotherClient(other, 1) < 5000);

  // the last one prepared is there to be invoked
  const int last = count - 1;
  EXPECT_TRUE(sendAll(fd, invocationOf(firstID + static_cast<uint32_t>(last), encodedInt(20) + encodedInt(22))));
  int sum = 0;
  fdread(fd, &sum);
  EXPECT_EQ(sum, 42 + last);
  EXPECT_EQ(p.echo("in step"), "in step");
}

// Resolving a (Connect "host:port" c) constraint opens a live outbound
// connection, and an (Invoke ...) constraint ships code to the peer and
// executes it there, both as a side effect of type-constraint resolution --
// not evaluation. Merely type-checking untrusted text carrying such
// annotations used to reach out over the network and run code on a remote
// peer before any decision to evaluate anything. Both are denied unless the
// embedding cc opts in with an exact-match host:port allowlist, and the two
// are independent: allowing a connection does not imply trusting that peer
// to run code.
static std::string testServerHostPort() {
  // the allowlist matches the literal string in the constraint, so the
  // spelling here has to be the one the tests write; "localhost" is what
  // the rest of this file uses
  return "localhost:" + hobbes::str::from(testServerPort());
}

static std::string testAuthenticatedServerHostPort() {
  return "localhost:" +
      hobbes::str::from(testAuthenticatedServerPort());
}

TEST_UNAUTHENTICATED(Net, connectConstraintDeniedByDefault) {
  hobbes::cc client;
  bool threw = false;
  try {
    client.compileFn<void()>("let x = (connection :: (Connect \"" + testServerHostPort() + "\" p) => p) in ()");
  } catch (std::exception& ex) {
    threw = true;
    EXPECT_TRUE(std::string(ex.what()).find("Connect constraint rejected") != std::string::npos);
  }
  EXPECT_TRUE(threw);
}

TEST_UNAUTHENTICATED(Net, connectConstraintAllowedWithExactAllowlist) {
  hobbes::cc client;
  client.enableRemoteConnections({testServerHostPort()});
  // must not throw: the exact allowlisted target is permitted to connect
  client.compileFn<void()>("let x = (connection :: (Connect \"" + testServerHostPort() + "\" p) => p) in ()")();
}

TEST(Net, connectConstraintUsesConfiguredSharedSecret) {
  hobbes::cc client;
  const std::string hostPort = testAuthenticatedServerHostPort();
  client.enableRemoteConnections({hostPort});
  client.setRemoteConnectionSharedSecret(hostPort,
                                         authenticatedServerSecret);
  client.compileFn<void()>(
      "let x = (connection :: (Connect \"" + hostPort +
      "\" p) => p) in ()")();
}

TEST_UNAUTHENTICATED(Net, invokeConstraintDeniedByDefaultEvenWhenConnectingIsAllowed) {
  hobbes::cc client;
  client.enableRemoteConnections({testServerHostPort()});
  bool threw = false;
  try {
    client.compileFn<void()>(
      "let c = (connection :: (Connect \"" + testServerHostPort() + "\" p) => p) in "
      "let x = invoke(c, `1+1`, ()) in ()"
    );
  } catch (std::exception& ex) {
    threw = true;
    EXPECT_TRUE(std::string(ex.what()).find("Invoke constraint rejected") != std::string::npos);
  }
  EXPECT_TRUE(threw);
}

// The remaining case -- both gates enabled, the full connect+invoke round
// trip succeeding -- is not automated here.
//
// Against this file's in-process server it deadlocks on the compiler lock:
// the test thread holds hccmtx (cc.C) for the whole of cc::compileFn while
// it blocks inside Client::remoteExpr, and the server thread needs that same
// lock to answer, since CCServer::prepare compiles the expression it was
// sent (net.C). Nothing here can drive a connect+invoke from a thread that
// is holding the compiler lock, which is what compiling the constraint does.
//
// (With the query now bounded, that deadlock is what
// invokingAPeerInThisProcessFailsInsteadOfHanging below asserts on.)
//
// Pointing it at a separate `hi -p` child instead does not finish either --
// left running for over six minutes -- and that one is not diagnosed. Both
// are properties of driving this from inside the test process, not of the
// gate: the denial paths above cover the gate, and the allowed path is
// reproducible directly against the binaries, where hi enables all three
// gates for a local session:
//
//   $ umask 077; echo secret > /tmp/netrepl.secret
//   $ (sleep 600 | ./hi -s -p 9601 --netrepl-secret-file /tmp/netrepl.secret) &
//                                              # a peer; stdin must be a pipe,
//                                              # hi registers it with epoll
//   (one command, split over lines here)
//   $ ./hi -s -x -o no-Safe
//       --netrepl-client-secret-file localhost:9601=/tmp/netrepl.secret
//       -e 'let c = (connection ::
//       (Connect "localhost:9601" p) => p) in
//       print(receive(invoke(c, `(\x.x+1)`, 41)))'
//   42
//
// -o no-Safe is required independently of these gates, because invoke's
// generated code names unsafeCast, which Safe denies.

// Resolving an (Invoke ...) constraint asks the peer for the type of the
// expression, and that happens while the constraint is being resolved --
// i.e. while this thread holds the process-wide compiler lock. A peer
// served by this same process can never answer, because building its reply
// means compiling the expression it was sent, which needs that same lock.
//
// This used to hang the process with no error: the test below could not be
// written at all, and a suite that reached it never finished. The wait is
// now bounded, so the compile fails and says why.
TEST_UNAUTHENTICATED(Net, invokingAPeerInThisProcessFailsInsteadOfHanging) {
  const long budget = 2000; // don't make the suite wait the full default
  long prev = getRemoteTypeQueryTimeoutMS();
  setRemoteTypeQueryTimeoutMS(budget);
  struct Restore {
    long v;
    ~Restore() { setRemoteTypeQueryTimeoutMS(this->v); }
  } restore{prev};

  const std::string hp = testServerHostPort();

  hobbes::cc client;
  // both gates open: the point here is what happens once the invoke is
  // permitted and the query goes out, not the denial paths above
  client.enableRemoteConnections({hp});
  client.enableRemoteInvocation({hp});
  bool threw = false;
  auto t0 = std::chrono::steady_clock::now();
  try {
    // Connect on its own is fine -- the handshake needs no compiling, which
    // is why this gets as far as the invoke before there is any trouble
    client.compileFn<void()>(
      "let c = (connection :: (Connect \"" + hp + "\" p) => p) in "
      "let x = invoke(c, `(\\x.x+1)`, 41) in ()"
    );
  } catch (std::exception& ex) {
    threw = true;
    EXPECT_TRUE(std::string(ex.what()).find(hp) != std::string::npos);
    EXPECT_TRUE(std::string(ex.what()).find("did not answer") != std::string::npos);
  }
  EXPECT_TRUE(threw);

  // it really waited for the peer rather than failing for some other reason
  // (a rejected handshake, a connection reset) that would produce an error
  // just as quickly
  auto waitedMS = std::chrono::duration_cast<std::chrono::milliseconds>(
    std::chrono::steady_clock::now() - t0).count();
  EXPECT_TRUE(waitedMS >= budget);

  // and the compiler still works afterwards -- the lock was given back
  EXPECT_EQ(client.compileFn<int()>("1+1")(), 2);
}

TEST_UNAUTHENTICATED(Net, aRetiredConnectionIsNotReusedForTheNextQuery) {
  // A query that gives up leaves the peer's reply still to come on that
  // socket, so reusing the connection would read it as the answer to the
  // next question -- compiling the next invoke against the previous
  // expression's result type. The connection is retired instead.
  //
  // Called directly like this the test thread is not holding the compiler
  // lock, so the server can answer, and nothing would be abandoned at the
  // default budget. This used to rely on a 1ms budget being shorter than
  // the server's answer; usually it was, but not always -- `x` is unbound,
  // the server has nothing to compile to say so, and on a quiet machine the
  // reply beat the deadline, the query failed with the server's error
  // instead of a timeout, and the connection was never retired. So hold
  // the compiler lock across the query instead: answering means compiling
  // (CCServer::prepare), which needs that lock, so the peer cannot reply
  // until the query has already given up. That is also the situation the
  // retirement exists for.
  long prev = getRemoteTypeQueryTimeoutMS();
  setRemoteTypeQueryTimeoutMS(50);
  struct Restore {
    long v;
    ~Restore() { setRemoteTypeQueryTimeoutMS(this->v); }
  } restore{prev};

  // deliberately not destroyed, the way makeConnection's Clients aren't:
  // the peer still owes this socket a reply, and closing it here would make
  // that write fail with EPIPE inside this very process
  auto* c = new Client("localhost:" + str::from(testServerPort()));

  auto la = LexicalAnnotation::null();
  {
    hlock _;
    EXPECT_EXCEPTION(c->remoteExpr(var("x", la), primty("int")));
  }

  // the second query must be refused outright rather than read the first
  // query's reply off the socket
  bool threw = false;
  try {
    c->remoteExpr(var("y", la), primty("int"));
  } catch (std::exception& ex) {
    threw = true;
    EXPECT_TRUE(std::string(ex.what()).find("retired") != std::string::npos);
  }
  EXPECT_TRUE(threw);
}

namespace {
// A peer for one connection: it answers the first type query with 'int',
// reads a second and says nothing, and then counts whatever else it is sent
// until it is told to stop.
struct QuietAfterOneAnswer {
  int               listener;
  std::atomic<bool> readSecondQuery{false};
  std::atomic<bool> stop{false};
  std::atomic<long> sentAfterwards{0};
  std::thread       t;

  explicit QuietAfterOneAnswer(int listener) : listener(listener) {
    this->t = std::thread([this] { this->serve(); });
  }
  ~QuietAfterOneAnswer() { finish(); ::close(this->listener); }

  long finish() {
    this->stop = true;
    if (this->t.joinable()) { this->t.join(); }
    return this->sentAfterwards.load();
  }

  void serve() {
    // (waiting for a connection gives way to being told to stop, so that a
    // test that fails before it connects does not wait here for ever)
    for (;;) {
      struct pollfd p;
      p.fd      = this->listener;
      p.events  = POLLIN;
      p.revents = 0;
      if (::poll(&p, 1, 10) > 0) { break; }
      if (this->stop) { return; }
    }
    int c = ::accept(this->listener, nullptr, nullptr);
    if (c < 0) { return; }
    withIOTimeouts(c);

    // (each read gives way to being told to stop, as the wait above does)
    auto readN = [&](void* b, size_t n) {
      size_t k = 0;
      while (k < n) {
        struct pollfd p;
        p.fd      = c;
        p.events  = POLLIN;
        p.revents = 0;
        if (::poll(&p, 1, 10) > 0) {
          ssize_t r = ::recv(c, static_cast<char*>(b) + k, n - k, MSG_DONTWAIT);
          if (r == 0 || (r < 0 && errno != EINTR && errno != EAGAIN && errno != EWOULDBLOCK)) { return false; }
          if (r > 0) { k += static_cast<size_t>(r); }
        } else if (this->stop) {
          return false;
        }
      }
      return true;
    };
    auto readSized = [&]() {
      size_t n = 0;
      if (!readN(&n, sizeof(n)) || n > (1 << 20)) { return false; }
      std::string x(n, '\0');
      return n == 0 || readN(&x[0], n);
    };
    auto readQuery = [&]() {
      uint8_t cmd = 0;
      exprid  eid = 0;
      return readN(&cmd, sizeof(cmd)) && cmd == 1 && readN(&eid, sizeof(eid)) && readSized() && readSized();
    };

    uint32_t version = 0;
    if (readN(&version, sizeof(version)) && readQuery() && sendRaw(c, typeReply(primty("int"))) && readQuery()) {
      this->readSecondQuery = true;

      // (once more after being told to stop, for what was sent just before)
      for (bool last = false; !last;) {
        last = this->stop.load();
        struct pollfd p;
        p.fd      = c;
        p.events  = POLLIN;
        p.revents = 0;
        if (::poll(&p, 1, last ? 0 : 10) > 0) {
          char    b[256];
          ssize_t r = ::recv(c, b, sizeof(b), MSG_DONTWAIT);
          if (r == 0) { break; }
          if (r > 0) { this->sentAfterwards += static_cast<long>(r); last = false; }
        }
      }
    }
    ::close(c);
  }
};

// Run a compiled invoke in a child process and say how it went. A child,
// because the refusal is an exception thrown from a function that compiled
// code calls, which ends the process on macOS and now and then on Linux
// (see the corrupt-model reads in Storage). What the child writes to the
// connection, if anything, reaches the peer in this process all the same.
//
// As there, an error that ends the child in its terminate handler counts as
// a refusal only if the unwinder cannot walk from the handler to the frame
// that made the call: if it can, something other than lost unwind info
// stopped the error (it left a noexcept function, say) and that is a
// failure. (Not on macOS, where a backtrace gets past compiled code that an
// exception does not.)
enum { InvokeRefused = 40, InvokeRefusedButNotDelivered, InvokeNotRefused, InvokeOtherError, InvokeStoppedShortOfCaller };

// an address in the frame that makes the call (see ScriptReadChild in Storage)
const char* retiredInvokeCallerMark = nullptr;

#if !defined(__APPLE__)
_Unwind_Reason_Code retiredInvokeReachesCaller(struct _Unwind_Context* ctx, void* reached) {
  // (strictly above: a frame called from the marked one may start right at it)
  if (reinterpret_cast<const char*>(_Unwind_GetCFA(ctx)) > retiredInvokeCallerMark) {
    *static_cast<bool*>(reached) = true;
    return _URC_NORMAL_STOP;
  }
  return _URC_NO_REASON;
}
#endif

[[noreturn]] void retiredInvokeTerminated() {
  int r = InvokeOtherError;
  try {
    if (auto e = std::current_exception()) std::rethrow_exception(e);
  } catch (std::exception& ex) {
    if (strstr(ex.what(), "retired") != nullptr) {
      bool reached = false;
#if !defined(__APPLE__)
      _Unwind_Backtrace(&retiredInvokeReachesCaller, &reached);
#endif
      r = reached ? InvokeStoppedShortOfCaller : InvokeRefusedButNotDelivered;
    }
  } catch (...) {
  }
  _exit(r);
}

[[noreturn]] void runRetiredInvoke(void (*invoke)()) {
  retiredInvokeCallerMark = static_cast<const char*>(__builtin_frame_address(0));
  std::set_terminate(&retiredInvokeTerminated);
  int r = InvokeOtherError;
  try {
    invoke();
    r = InvokeNotRefused;
  } catch (std::exception& ex) {
    if (strstr(ex.what(), "retired") != nullptr) r = InvokeRefused;
  } catch (...) {
  }
  _exit(r);
}

int invokeInAChild(void (*invoke)()) {
  std::cout.flush();
  std::cerr.flush();
  pid_t pid = fork();
  if (pid == -1) {
    return -1;
  }
  if (pid == 0) {
    runRetiredInvoke(invoke);
  }

  // (a child that hangs is a failure rather than a hung test run)
  int ws = 0;
  const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(60);
  for (;;) {
    pid_t w = waitpid(pid, &ws, WNOHANG);
    if (w == pid) break;
    if ((w == -1 && errno != EINTR) || std::chrono::steady_clock::now() >= deadline) {
      kill(pid, SIGKILL);
      while (waitpid(pid, &ws, 0) == -1 && errno == EINTR) { }
      return -1;
    }
    std::this_thread::sleep_for(std::chrono::milliseconds(5));
  }
  return WIFEXITED(ws) ? WEXITSTATUS(ws) : -1;
}
}

TEST(Net, anInvokeCompiledBeforeItsConnectionWasRetiredWritesNothing) {
  // The code compiled for an invoke wrote the command, the expression's id
  // and the argument to the connection and then queued the read of the
  // result, and none of that asked whether the connection could still be
  // used. On one retired since the invoke was compiled, the call still went
  // to the peer, and the error came only when the result was asked for. Now
  // the compiled code asks first, and fails with nothing written.
  SocketDir dir;
  const std::string path = dir.file("retired.sock");
  QuietAfterOneAnswer peer(allocateFileSocketServer(path));

  hobbes::cc client;
  client.enableRemoteConnections({path});
  client.enableRemoteInvocation({path});
  client.define("conn", "connection :: (Connect \"" + path + "\" p) => p");
  auto invoke = client.compileFn<void()>("let x = invoke(conn, `(\\x.x+1)`, 41) in ()");

  // the connection that was compiled against
  const TApp* connty = is<TApp>(client.unsweetenExpression(client.readExpr("conn"))->type()->monoType());
  EXPECT_TRUE(connty != nullptr && connty->args().size() == 1);
  const TLong* handle = is<TLong>(connty->args()[0]);
  EXPECT_TRUE(handle != nullptr);
  auto* conn = reinterpret_cast<Client*>(handle->value());
  EXPECT_TRUE(isAllocatedConnection(conn));

  // retire it: a query that the peer reads and never answers
  long prev = getRemoteTypeQueryTimeoutMS();
  setRemoteTypeQueryTimeoutMS(50);
  struct Restore {
    long v;
    ~Restore() { setRemoteTypeQueryTimeoutMS(this->v); }
  } restore{prev};

  auto la = LexicalAnnotation::null();
  EXPECT_TRUE(whyNot([&] { conn->remoteExpr(var("y", la), primty("int")); }).find("did not answer") != std::string::npos);

  const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(20);
  while (!peer.readSecondQuery && std::chrono::steady_clock::now() < deadline) {
    std::this_thread::sleep_for(std::chrono::milliseconds(1));
  }
  EXPECT_TRUE(peer.readSecondQuery.load());

  // what the compiled code calls refuses the connection, by name
  const auto h = static_cast<size_t>(handle->value());
  EXPECT_TRUE(whyNot([&] { Client::unsafeRequireUsable(h); }).find("retired") != std::string::npos);
  EXPECT_TRUE(whyNot([&] { Client::unsafeAppendReadFn(h, nullptr); }).find("retired") != std::string::npos);

  // and the compiled invoke is refused before it has written anything
  const int r = invokeInAChild(invoke);
  if (r == InvokeRefusedButNotDelivered) {
    std::cout << "      (invoke refused, but the error could not be thrown through compiled code)" << std::endl;
  }
  EXPECT_TRUE(r == InvokeRefused || r == InvokeRefusedButNotDelivered);
  EXPECT_EQ(peer.finish(), 0L);
}

TEST_UNAUTHENTICATED(Net, aNewConnectionCannotInvokeWhatAClosedOnePrepared) {
  // The server kept what a connection had prepared under the connection's
  // descriptor, and kept it after the connection had gone. The next peer to
  // be accepted is given the lowest free descriptor -- the one just closed --
  // and could invoke the departed peer's expressions without preparing
  // anything (and the entries were never freed).
  const int port = testServerPort();
  const std::string invocation = invocationOf(1, encodedInt(7)); // the id that prepareRequest() prepares

  // a few connections that each prepare an expression and use it ...
  std::vector<int> before;
  for (int i = 0; i < 4; ++i) {
    before.push_back(withIOTimeouts(connectSocket("localhost", port)));
    EXPECT_TRUE(sendAll(before.back(), prepareRequest()));
    EXPECT_EQ(recvStatus(before.back()), 1);
    EXPECT_TRUE(sendAll(before.back(), invocation));
    int reply = 0;
    EXPECT_EQ(::recv(before.back(), &reply, sizeof(reply), MSG_WAITALL), ssize_t(sizeof(reply)));
    EXPECT_EQ(reply, 7);
  }
  // ... and then go. The server has closed its end, and so freed the
  // descriptor, by the time the end of its output is read here
  for (int fd : before) {
    ::shutdown(fd, SHUT_WR);
    EXPECT_TRUE(closedByServer(fd));
  }
  for (int fd : before) {
    ::close(fd);
  }

  // Now new connections, one at a time so that the server accepts each on
  // the lowest descriptor it has free. Each invokes the same id having
  // prepared nothing: it must be dropped, not answered. (They are kept open
  // to the end, so that between them they take every descriptor freed above.)
  const uint32_t version = 0x00010000;
  std::vector<int> after;
  for (int i = 0; i < 8; ++i) {
    after.push_back(withIOTimeouts(connectSocket("localhost", port)));
    EXPECT_TRUE(sendAll(after.back(), std::string(reinterpret_cast<const char*>(&version), sizeof(version)) + invocation));
    int reply = 0;
    EXPECT_EQ(::recv(after.back(), &reply, sizeof(reply), MSG_WAITALL), ssize_t(0));
  }
  for (int fd : after) {
    ::close(fd);
  }
}

// A quoted expression is evaluated by the peer it is sent to, in the peer's
// scope: a name in it that is also a local variable where the quote was
// written is the peer's variable of that name. (The whole round trip can't be
// driven from here -- see above -- so this asks the server directly for the
// type of the expression that the compiled 'case' holds, which is the
// question that resolving its Invoke constraint would ask.)
TEST_UNAUTHENTICATED(Net, quotedExpressionsAreSentAsWritten) {
  const int port = testServerPort();
  c().define("quotedInServerScope", "1000");

  hobbes::cc client;
  ExprPtr e = client.unsweetenExpression(client.readExpr(
    "case (|A=\"a\"|::|A:[char]|) of |A:quotedInServerScope = `(\\x.x+quotedInServerScope)`|"
  ));
  const TApp* q = is<TApp>(e->type()->monoType());
  EXPECT_TRUE(q != nullptr && q->args().size() == 1);
  const TExpr* qe = is<TExpr>(q->args()[0]);
  EXPECT_TRUE(qe != nullptr);

  Client peer("localhost:" + str::from(port));
  EXPECT_TRUE(*peer.output(qe->expr(), primty("int")) == *primty("int"));
}

namespace hobbes {
void readOrMark(int fd, char* data, size_t size);
void writeOrMark(int fd, const char* data, size_t size);
}

TEST_UNAUTHENTICATED(Net, protectedRecordsCoverSynchronousAndAsynchronousRPCs) {
  startCustomAuthTestServers();
  const int port = protectedAuthServerPort;
  const TestChallengeClient auth(testAuthUser, testAuthKey, testAuthMechanism, true);
  testNotingServerPort();

  PayloadClient sync(timedConnection(port), auth);
  const std::string payload(2 * net::maxNetREPLRecordPlaintextBytes + 13, 'a');
  EXPECT_EQ(sync.echo(payload), payload);
  const auto numbers = sync.upTo(10000);
  EXPECT_EQ(numbers.size(), size_t(10001));
  EXPECT_EQ(numbers.at(10000), int64_t(10000));
  sync.reconnect(timedConnection(port), auth);
  EXPECT_EQ(sync.echo("after reconnect"), "after reconnect");

  AsyncClient async(timedConnection(port), auth);
  async.add(1, 2, [](int) { EXPECT_TRUE(false); });
  async.reconnect(timedConnection(port), auth);
  int result = 0;
  bool receivedUnitVariant = false;
  async.add(20, 22, [&](int value) { result = value; });
  async.nothing([&](const V& actual) {
    EXPECT_EQ(actual, V::Nothing(hobbes::unit()));
    receivedUnitVariant = true;
  });
  for (int i = 0; i < 30 && async.pendingRequests() != 0; ++i) {
    pollfd pfd = {async.fd(), POLLIN, 0};
    if (poll(&pfd, 1, 1000) > 0) async.step();
  }
  EXPECT_EQ(async.pendingRequests(), size_t(0));
  EXPECT_EQ(result, 42);
  EXPECT_TRUE(receivedUnitVariant);

  hobbes::Client dynamic("localhost:" + str::from(port), auth);
  auto rid = dynamic.remoteExpr(c().readExpr(R"(\x.x)"), primty("int"));
  EXPECT_EQ(show(dynamic.output(rid)), "int");

  // The same descriptor primitives used by compiled Connect invocations must
  // protect both the command and its arguments and verify the reply.
  const uint8_t invoke = HNET_CMD_INVOKE;
  const int argument = 42;
  writeOrMark(dynamic.fd(), reinterpret_cast<const char*>(&invoke), sizeof(invoke));
  writeOrMark(dynamic.fd(), reinterpret_cast<const char*>(&rid), sizeof(rid));
  writeOrMark(dynamic.fd(), reinterpret_cast<const char*>(&argument), sizeof(argument));
  const size_t reply = dynamic.appendReadFn([](int fd) -> char* {
    auto value = std::make_unique<int>();
    readOrMark(fd, reinterpret_cast<char*>(value.get()), sizeof(int));
    return reinterpret_cast<char*>(value.release());
  });
  auto answer = std::unique_ptr<int>(reinterpret_cast<int*>(dynamic.readValue(reply)));
  EXPECT_EQ(*answer, argument);
}

TEST(Net, protectedRecordModeRequiresMatchingPeersAndProtectors) {
  startCustomAuthTestServers();
  const TestChallengeClient auth(testAuthUser, testAuthKey, testAuthMechanism, true);
  const TestChallengeClient plain(testAuthUser, testAuthKey);
  const TestChallengeClient missing(testAuthUser, testAuthKey, testAuthMechanism, true, false);
  EXPECT_EXCEPTION(SyncClient(timedConnection(protectedAuthServerPort), plain));
  EXPECT_EXCEPTION(SyncClient(timedConnection(customAuthServerPort), auth));
  EXPECT_EXCEPTION(SyncClient(timedConnection(protectedAuthServerPort), missing));
  EXPECT_EXCEPTION(SyncClient(timedConnection(missingProtectorServerPort), auth));
  EXPECT_EXCEPTION(installNetREPL(0, &recordingServer(), std::make_shared<TestChallengeAuthenticator>(true)));
}

TEST(Net, incompleteAndInvalidProtectedRecordsDoNotStallTheListener) {
  startCustomAuthTestServers();
  const int port = protectedAuthServerPort;
  const TestChallengeClient auth(testAuthUser, testAuthKey, testAuthMechanism, true);
  const int fd = timedConnection(port);
  auto socket = net::openNetREPLSocket(fd, &auth);
  const uint32_t length = htonl(5);
  const char* bytes = reinterpret_cast<const char*>(&length);
  EXPECT_TRUE(sendAll(fd, std::string(bytes, 1)));
  {
    SyncClient healthy(timedConnection(port), auth);
    EXPECT_EQ(healthy.add(20, 22), 42);
  }
  EXPECT_TRUE(sendAll(fd, std::string(bytes + 1, sizeof(length) - 1) + "bogus"));
  char received = 0;
  EXPECT_EQ(recv(fd, &received, 1, 0), ssize_t(0));
  close(fd);

  const int oversized = timedConnection(port);
  net::openNetREPLSocket(oversized, &auth);
  const uint32_t tooLarge = htonl(net::maxNetREPLRecordTokenBytes + 1);
  EXPECT_TRUE(sendAll(oversized, std::string(reinterpret_cast<const char*>(&tooLarge), sizeof(tooLarge))));
  EXPECT_EQ(recv(oversized, &received, 1, 0), ssize_t(0));
  close(oversized);
}

// how many descriptors this process has open
static size_t openDescriptorCount() {
  struct rlimit lim;
  long          maxfd = (::getrlimit(RLIMIT_NOFILE, &lim) == 0 && lim.rlim_cur != RLIM_INFINITY) ? static_cast<long>(lim.rlim_cur) : 65536;
  size_t        n     = 0;
  for (long fd = 0; fd < std::min<long>(maxfd, 65536); ++fd) {
    if (::fcntl(static_cast<int>(fd), F_GETFD) != -1) {
      ++n;
    }
  }
  return n;
}

// A client may ask to connect from a given local address. When that address
// could not be bound, the socket made for the attempt was left open. The local
// address here is from a range kept for documentation (192.0.2.0/24), which
// no host is given, so the bind fails before anything is sent.
TEST(Net, connectingFromALocalAddressThatCannotBeBoundLeavesNoSocketOpen) {
  // A host can be set up to bind addresses that are not its own (on Linux,
  // net.ipv4.ip_nonlocal_bind), or might have been given this one. The
  // attempts below would then really try to connect, so there is nothing to
  // check on such a host.
  {
    struct sockaddr_in probeAddr;
    memset(&probeAddr, 0, sizeof(probeAddr));
    probeAddr.sin_family = AF_INET;
    probeAddr.sin_port   = 0;
    EXPECT_EQ(inet_pton(AF_INET, "192.0.2.1", &probeAddr.sin_addr), 1);

    int probe = socket(AF_INET, SOCK_STREAM, 0);
    EXPECT_TRUE(probe != -1);
    const bool bound = bind(probe, reinterpret_cast<const struct sockaddr*>(&probeAddr), sizeof(probeAddr)) == 0;
    close(probe);
    if (bound) {
      std::cout << "      (192.0.2.1 can be bound on this host, so a failed bind cannot be tested here)" << std::endl;
      return;
    }
  }

  // A leak is one descriptor for each attempt, in every round. Other threads
  // of this process may open or close a descriptor of their own meanwhile, so
  // the count is not required to stay exactly where it was: a round passes if
  // it grew by no more than 2 (far below the 20 that a leak adds, even if
  // another thread closed a few), and one passing round in three is enough
  // (a leak fails all three; unrelated opens would have to land in each).
  const size_t attempts = 20;
  const size_t slack    = 2;
  bool         steady   = false;
  for (size_t round = 0; round < 3 && !steady; ++round) {
    const size_t before = openDescriptorCount();
    size_t       threw  = 0;
    for (size_t i = 0; i < attempts; ++i) {
      try {
        int s = hobbes::net::makeConnection("192.0.2.1", "127.0.0.1", "9");
        close(s);
      } catch (std::exception& ex) {
        if (std::string(ex.what()).find("Cannot connect to 127.0.0.1:9") == 0) {
          ++threw;
        }
      }
    }
    const size_t after = openDescriptorCount();

    EXPECT_EQ(threw, attempts);
    steady = after <= before + slack;
  }
  EXPECT_TRUE(steady);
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

// a client that has sent the word that a connection to a net REPL opens
// with, for as long as this lives
class TestPeer {
public:
  explicit TestPeer(int listener) : fd(::socket(AF_INET, SOCK_STREAM, 0)) {
    sockaddr_in addr = {};
    socklen_t len = sizeof(addr);
    const uint32_t version = net::netREPLVersion;
    if (this->fd < 0 ||
        ::getsockname(listener, reinterpret_cast<sockaddr*>(&addr), &len) != 0 ||
        ::connect(this->fd, reinterpret_cast<sockaddr*>(&addr), sizeof(addr)) != 0 ||
        ::send(this->fd, &version, sizeof(version), 0) != static_cast<ssize_t>(sizeof(version))) {
      if (this->fd >= 0) { ::close(this->fd); }
      throw std::runtime_error("Unable to connect to a net REPL listener");
    }
  }
  ~TestPeer() { ::close(this->fd); }
  TestPeer(const TestPeer&) = delete;
  TestPeer& operator=(const TestPeer&) = delete;
private:
  int fd;
};

// (a net REPL keeps a connection for as long as its client does: see the end
// of the test for those)
bool letGo(const TestPeer&) {
  return true;
}

// counts the connections that a listener hands over, and those that end
class CountingNetREPLServer : public NullNetREPLServer {
public:
  void connect(int) override { ++this->connected; }
  void disconnect(int) override { ++this->disconnected; }
  size_t connected = 0;
  size_t disconnected = 0;
};

} // namespace

TEST_UNAUTHENTICATED(Net, netREPLListenerHoldsOffAfterAnAcceptThatFails) {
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

    const std::string failure = "failed to accept a connection on the net REPL listener on descriptor ";
    const std::string again   = "accepting connections on the net REPL listener on descriptor ";

    // (a connection that was served is one that the server was given, which
    // is after the listener has read the word it opens with)
    CountingNetREPLServer server;
    auto served = [&]() { return server.connected; };

    {
      RegisteredListener l(installNetREPL(0, &server));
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
      RegisteredListener next(installNetREPL(0, &server));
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
    // (the clients have closed their connections, and so does the server)
    LISTENER_CHECK(until([&]() { return server.disconnected == server.connected; }));
    LISTENER_CHECK(watchedAgain() <= failed());
    LISTENER_CHECK(count("can't ") == 0);
  });
}

namespace hobbes {
// (in lib/hobbes/ipc/net.C, and in no header)
bool readNetREPLRequestFields(const char*, size_t, uint8_t*, uint32_t*, size_t[3], size_t[3], size_t*, size_t*);
}

// The handler of a request reads its fields through readRequestFields: a
// frame is read to its end, and one that is shorter than its fields is
// refused at the field that is short, with nothing read past the frame.
TEST(Net, requestFieldsAreReadFromTheFrameOnly) {
  // a prepare of a serialized expression: the command, the eid, and two
  // blobs of 3 and 2 bytes
  std::string f;
  f.push_back('\x01');
  const uint32_t id = 7;
  f.append(reinterpret_cast<const char*>(&id), sizeof(id));
  for (size_t l : { size_t(3), size_t(2) }) {
    f.append(reinterpret_cast<const char*>(&l), sizeof(l));
    f.append(l, 'x');
  }

  uint8_t  cmd = 0;
  uint32_t eid = 0;
  size_t   at[3] = {0, 0, 0};
  size_t   len[3] = {0, 0, 0};
  size_t   fields = 0;
  size_t   end = 0;
  EXPECT_TRUE(hobbes::readNetREPLRequestFields(f.data(), f.size(), &cmd, &eid, at, len, &fields, &end));
  EXPECT_EQ(static_cast<int>(cmd), 1);
  EXPECT_EQ(eid, id);
  EXPECT_EQ(fields, size_t(4));
  EXPECT_EQ(end, f.size());
  EXPECT_EQ(at[0], size_t(13));
  EXPECT_EQ(len[0], size_t(3));
  EXPECT_EQ(at[1], size_t(24));
  EXPECT_EQ(len[1], size_t(2));

  // every shorter frame is refused, after the fields that are all there
  for (size_t n = 0; n < f.size(); ++n) {
    EXPECT_TRUE(!hobbes::readNetREPLRequestFields(f.data(), n, &cmd, &eid, at, len, &fields, &end));
    EXPECT_EQ(fields, n < 1 ? size_t(0) : n < 5 ? size_t(1) : n < 16 ? size_t(2) : size_t(3));
    EXPECT_TRUE(end <= n);
  }

  // a length that says more than the frame holds, up to the most it can say
  for (size_t l : { size_t(4), size_t(1) << 32, static_cast<size_t>(-1), static_cast<size_t>(-1) - 7 }) {
    std::string g = f;
    std::memcpy(&g[16], &l, sizeof(l));
    EXPECT_TRUE(!hobbes::readNetREPLRequestFields(g.data(), g.size(), &cmd, &eid, at, len, &fields, &end));
    EXPECT_EQ(fields, size_t(3));
    EXPECT_TRUE(end <= g.size());
  }

  // a first byte that is no command
  const char none = '\x03';
  EXPECT_TRUE(!hobbes::readNetREPLRequestFields(&none, 1, &cmd, &eid, at, len, &fields, &end));
  EXPECT_EQ(fields, size_t(1));
}
