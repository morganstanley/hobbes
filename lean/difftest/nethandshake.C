/*
 * The group LeanNetHandshake: has the model of a network listener's handshake
 * (lean/HobbesCore/NetHandshake.lean) checked against the one in
 * lib/hobbes/ipc/net.C.
 *
 * With HOBBES_LEAN_NETHANDSHAKE naming a file, it installs three listeners on
 * unix sockets: one with no authenticator, one with a shared secret, and one
 * with an authenticator whose sessions do what the first byte of a token
 * says ('A' accepts, 'C' goes on, 'X' throws, anything else refuses; the
 * rest of the token is the answer). It connects to them many times, sends
 * each connection some bytes in some number of packets, has the event loop
 * run after each, and writes a line
 *
 *   KIND | PACKET PACKET ... | ANSWERS | served LEFT
 *   KIND | PACKET PACKET ... | ANSWERS | dropped
 *   KIND | PACKET PACKET ... | ANSWERS | waiting
 *
 * with the bytes in hex ("-" for none): what the listener sent back, and
 * whether it called Server::connect (with how many bytes it had not read
 * when it did), closed the connection, or is waiting for more. Nothing is
 * sent to a connection once it is served.
 *
 * It then has the client's half (authenticateSession in
 * include/hobbes/netauth.H) open sessions with the same listeners, with the
 * secret or another, or with a mechanism of the test's whose session sends
 * the tokens it is given, and writes
 *
 *   x KIND secret SECRET | accepted TOKEN | served
 *   x KIND MECHANISM MAXTOKEN TOKEN,TOKEN,... | refused | unserved
 *
 * with how it ended for the client (and the server's last token) and
 * whether the listener called Server::connect.
 *
 * 'difftest --nethandshake' has the model take the same packets, and the
 * model's client and listener make the same exchanges, and compares.
 */
#include <hobbes/hobbes.H>
#include <hobbes/ipc/net.H>
#include <hobbes/events/events.H>
#include "test.H"

#include <cerrno>
#include <cstdlib>
#include <cstring>
#include <atomic>
#include <fstream>
#include <string>
#include <thread>
#include <vector>

#include <sys/ioctl.h>
#include <sys/socket.h>
#include <sys/un.h>
#include <unistd.h>

namespace {

std::string hex(const std::string& s) {
  static const char* ds = "0123456789abcdef";
  if (s.empty()) {
    return "-";
  }
  std::string r;
  r.reserve(s.size() * 2);
  for (char c : s) {
    const auto b = static_cast<unsigned char>(c);
    r.push_back(ds[b >> 4]);
    r.push_back(ds[b & 0x0f]);
  }
  return r;
}

const char*  theSecret    = "s3cret!";
const char*  theMechanism = "lean";
const size_t theMaxToken  = 48;

// says when a connection is served, and with how much not yet read. What is
// not read is taken here, so that the bytes after a handshake are not read
// as requests.
struct Counting : hobbes::Server {
  bool   served = false;
  size_t left   = 0;

  void connect(int c) override {
    this->served = true;
    int n = 0;
    if (ioctl(c, FIONREAD, &n) == 0 && n > 0) {
      this->left = static_cast<size_t>(n);
      std::vector<char> b(this->left);
      size_t got = 0;
      while (got < b.size()) {
        const ssize_t r = recv(c, b.data() + got, b.size() - got, MSG_DONTWAIT);
        if (r <= 0) {
          break;
        }
        got += static_cast<size_t>(r);
      }
    }
  }
  hobbes::ExprPtr     readExpr(const std::string&) override { return hobbes::ExprPtr(); }
  hobbes::MonoTypePtr prepare(int, hobbes::exprid, const hobbes::ExprPtr&, const hobbes::MonoTypePtr&) override { return hobbes::MonoTypePtr(); }
  void                evaluate(int, hobbes::exprid) override {}
  void                disconnect(int) override {}
};

struct Scripted : hobbes::NetREPLAuthenticator {
  std::string mechanism() const override { return theMechanism; }
  size_t maxTokenBytes() const override { return theMaxToken; }

  std::unique_ptr<hobbes::NetREPLAuthSession> newSession(int) override {
    struct Session : hobbes::NetREPLAuthSession {
      Result step(const std::string& token, std::string* reply) override {
        if (token.empty()) {
          return Result::Reject;
        }
        switch (token[0]) {
        case 'A': *reply = token.substr(1); return Result::Accept;
        case 'C': *reply = token.substr(1); return Result::Continue;
        case 'X': throw std::runtime_error("this session cannot go on");
        default:  return Result::Reject;
        }
      }
    };
    return std::unique_ptr<hobbes::NetREPLAuthSession>(new Session());
  }
};

struct Maker {
  unsigned int rnd = 24680;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }

  std::string bytes(size_t n) {
    std::string r;
    for (size_t i = 0; i < n; ++i) {
      r.push_back(static_cast<char>(next() & 0xff));
    }
    return r;
  }

  static std::string word(uint32_t w) {
    return std::string(reinterpret_cast<const char*>(&w), sizeof(w));
  }
  static std::string sized(size_t n, const std::string& data) {
    return std::string(reinterpret_cast<const char*>(&n), sizeof(n)) + data;
  }
  static std::string sized(const std::string& data) { return sized(data.size(), data); }

  std::string token(int kind) {
    if (kind == 1) {
      const std::string s = theSecret;
      switch (next() % 8) {
      case 0: return sized(s.substr(0, s.size() - 1));
      case 1: return sized(s + std::string(1, '\0'));
      case 2: { std::string t = s; t[next() % t.size()] ^= static_cast<char>(1 + next() % 255); return sized(t); }
      case 3: return sized("");
      case 4: return sized(s + s);
      default: return sized(s);
      }
    }
    switch (next() % 12) {
    case 0: return sized("A");
    case 1: return sized("A" + bytes(1 + next() % 6));
    case 2: return sized("R");
    case 3: return sized("X");
    case 4: return sized("");
    case 5: return sized(theMaxToken + 1 + next() % 3, bytes(next() % 4));     // more than the listener takes
    case 6: return sized(static_cast<size_t>(1) << (next() % 64), bytes(next() % 4));
    case 7: return sized(bytes(1 + next() % theMaxToken));
    case 8: return sized("C" + bytes(theMaxToken - 1));                       // as long as it takes
    default: return sized("C" + bytes(next() % 9));
    }
  }

  // what a client might send a listener of this kind
  std::string stream(int kind) {
    static const uint32_t words[] = { 0x00010000, 0x00010001, 0x00010002, 0x00010003 };
    std::string r;
    switch (next() % 8) {
    case 0:  r += word(words[next() % 4]); break;
    case 1:  r += bytes(4); break;
    default: r += word(words[kind]); break;
    }
    if (kind == 2 || next() % 16 == 0) {
      switch (next() % 10) {
      case 0: r += sized("other"); break;
      case 1: r += sized(""); break;
      case 2: r += sized(65 + next() % 3, bytes(next() % 70)); break;         // a name too long to be one
      case 3: r += sized(static_cast<size_t>(-1) - next() % 9, bytes(next() % 4)); break;
      case 4: r += sized(bytes(64)); break;
      default: r += sized(theMechanism); break;
      }
    }
    size_t n = 1 + next() % 4;
    if (kind == 2 && next() % 12 == 0) {
      n = 28 + next() % 10; // enough to come to the end of the rounds
      for (size_t i = 0; i < n; ++i) {
        r += sized("C" + bytes(next() % 3));
      }
      r += token(kind);
    } else {
      for (size_t i = 0; i < n; ++i) {
        r += token(kind);
      }
    }
    switch (next() % 8) {
    case 0: r = r.substr(0, next() % (r.size() + 1)); break;
    case 1: r += bytes(1 + next() % 12); break;
    case 2: r[next() % r.size()] = static_cast<char>(next() & 0xff); break;
    default: break;
    }
    return r;
  }

  std::vector<std::string> packets(const std::string& s) {
    std::vector<std::string> r;
    const unsigned int how = next() % 3;
    if (how == 0 || s.empty()) {
      r.push_back(s);
      return r;
    }
    const size_t most = how == 1 ? 7 : (s.size() < 48 ? 1 : 40);
    for (size_t i = 0; i < s.size();) {
      const size_t n = std::min<size_t>(s.size() - i, 1 + next() % most);
      r.push_back(s.substr(i, n));
      i += n;
    }
    return r;
  }
};

// a client's mechanism whose session sends the tokens it was made with, one
// a round, and an empty one when they are spent
struct Tokens : hobbes::net::NetREPLClientAuthenticator {
  std::string              name;
  size_t                   most;
  std::vector<std::string> toks;
  mutable std::string      last;

  std::string mechanism() const override { return this->name; }
  size_t maxTokenBytes() const override { return this->most; }

  std::unique_ptr<hobbes::net::NetREPLClientAuthSession> begin() const override {
    struct Session : hobbes::net::NetREPLClientAuthSession {
      const Tokens* from;
      size_t        i = 0;
      explicit Session(const Tokens* from) : from(from) {}
      std::string next(const std::string&) override {
        return this->i < this->from->toks.size() ? this->from->toks[this->i++] : std::string();
      }
      void accepted(const std::string& finalToken) override { this->from->last = finalToken; }
    };
    return std::unique_ptr<hobbes::net::NetREPLClientAuthSession>(new Session(this));
  }
};

int connectTo(const std::string& path) {
  const int c = socket(AF_UNIX, SOCK_STREAM, 0);
  if (c < 0) {
    return -1;
  }
  sockaddr_un a;
  std::memset(&a, 0, sizeof(a));
  a.sun_family = AF_UNIX;
  std::strncpy(a.sun_path, path.c_str(), sizeof(a.sun_path) - 1);
  if (connect(c, reinterpret_cast<sockaddr*>(&a), sizeof(a)) != 0) {
    close(c);
    return -1;
  }
  return c;
}

void pump(size_t times) {
  for (size_t i = 0; i < times; ++i) {
    hobbes::stepEventLoop(0);
  }
}

#if defined(MSG_NOSIGNAL)
const int sendFlags = MSG_NOSIGNAL;
#else
const int sendFlags = 0;
#endif

}

TEST(LeanNetHandshake, Written) {
  const char* path = std::getenv("HOBBES_LEAN_NETHANDSHAKE");
  if (path == nullptr) {
    return;
  }
  std::ofstream out(path);
  EXPECT_TRUE(static_cast<bool>(out));

  char dirt[] = "/tmp/hobbes-lean-hs-XXXXXX";
  EXPECT_TRUE(mkdtemp(dirt) != nullptr);
  const std::string dir = dirt;

  static Counting servers[3];
  const std::string paths[3] = { dir + "/plain", dir + "/secret", dir + "/named" };
  const int listeners[3] = {
    hobbes::installNetREPL(paths[0], &servers[0]),
    hobbes::installNetREPL(paths[1], &servers[1], std::string(theSecret)),
    hobbes::installNetREPL(paths[2], &servers[2], std::shared_ptr<hobbes::NetREPLAuthenticator>(new Scripted()))
  };

  Maker m;
  size_t lines = 0, served = 0, dropped = 0;
  for (unsigned int i = 0; i < 6000; ++i) {
    const int kind = static_cast<int>(i % 3);
    const std::vector<std::string> ps = m.packets(m.stream(kind));

    Counting& sv = servers[kind];
    sv.served = false;
    sv.left   = 0;

    const int c = connectTo(paths[kind]);
    EXPECT_TRUE(c >= 0);
    pump(2);

    out << kind << " |";
    for (const auto& p : ps) {
      out << " " << hex(p);
      if (!sv.served) {
        (void)send(c, p.data(), p.size(), sendFlags);
        pump(p.size() + 4);
      }
    }

    std::string answers;
    bool closed = false;
    while (true) {
      char b[512];
      const ssize_t r = recv(c, b, sizeof(b), MSG_DONTWAIT);
      if (r > 0) {
        answers.append(b, static_cast<size_t>(r));
      } else if (r == 0) {
        closed = true;
        break;
      } else if (errno == EINTR) {
        continue;
      } else {
        closed = !(errno == EAGAIN || errno == EWOULDBLOCK);
        break;
      }
    }

    out << " | " << hex(answers) << " | ";
    if (sv.served) {
      out << "served " << sv.left;
      ++served;
    } else if (closed) {
      out << "dropped";
      ++dropped;
    } else {
      out << "waiting";
    }
    out << "\n";
    ++lines;

    close(c);
    pump(3);
  }

  // the client's half, against the same listeners
  size_t let = 0, kept = 0;
  for (unsigned int i = 0; i < 3000; ++i) {
    const int kind = static_cast<int>(m.next() % 12 == 0 ? m.next() % 3 : (i % 2 == 0 ? 1 : 2));
    Counting& sv = servers[kind];
    sv.served = false;
    sv.left   = 0;

    std::unique_ptr<hobbes::net::NetREPLClientAuthenticator> auth;
    Tokens* toks = nullptr;
    out << "x " << kind << " ";
    if (i % 2 == 0) {
      std::string secret = theSecret;
      switch (m.next() % 6) {
      case 0: secret = secret.substr(0, secret.size() - 1); break;
      case 1: secret += std::string(1, '\0'); break;
      case 2: secret[m.next() % secret.size()] ^= static_cast<char>(1 + m.next() % 255); break;
      case 3: secret = m.bytes(1 + m.next() % 20); break;
      default: break;
      }
      out << "secret " << hex(secret);
      auth.reset(new hobbes::net::NetREPLSharedSecret(secret));
    } else {
      toks = new Tokens();
      toks->name = m.next() % 8 == 0 ? "other" : theMechanism;
      toks->most = m.next() % 4 == 0 ? m.next() % 6 : 64;
      size_t n = m.next() % 5;
      if (m.next() % 10 == 0) {
        n = 29 + m.next() % 6;
      }
      for (size_t k = 0; k < n; ++k) {
        toks->toks.push_back("C" + m.bytes(m.next() % 8));
      }
      switch (m.next() % 6) {
      case 0: toks->toks.push_back("R"); break;
      case 1: toks->toks.push_back("X"); break;
      case 2: toks->toks.push_back("C" + m.bytes(theMaxToken + m.next() % 3)); break; // one the listener may not take
      case 3: break;
      default: toks->toks.push_back("A" + m.bytes(m.next() % 3 == 0 ? 0 : m.next() % 8)); break;
      }
      out << toks->name << " " << toks->most << " ";
      if (toks->toks.empty()) {
        out << "-";
      }
      for (size_t k = 0; k < toks->toks.size(); ++k) {
        out << (k == 0 ? "" : ",") << hex(toks->toks[k]);
      }
      auth.reset(toks);
    }

    const int c = connectTo(paths[kind]);
    EXPECT_TRUE(c >= 0);
    pump(2);

    std::atomic<int> done(0); // 1: accepted, 2: refused
    std::thread client([&]() {
      try {
        hobbes::net::authenticateSession(c, *auth);
        done = 1;
      } catch (std::exception&) {
        done = 2;
      }
    });
    while (done == 0) {
      hobbes::stepEventLoop(1);
    }
    client.join();
    pump(4);

    if (done == 1) {
      out << " | accepted " << hex(toks != nullptr ? toks->last : std::string());
      ++let;
    } else {
      out << " | refused";
      ++kept;
    }
    out << " | " << (sv.served ? "served" : "unserved") << "\n";
    ++lines;

    close(c);
    pump(3);
  }

  for (int k = 0; k < 3; ++k) {
    hobbes::unregisterEventHandler(listeners[k]);
    close(listeners[k]);
    unlink(paths[k].c_str());
  }
  rmdir(dir.c_str());

  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
  EXPECT_TRUE(lines == 9000);
  EXPECT_TRUE(let > 300);
  EXPECT_TRUE(kept > 300);
  EXPECT_TRUE(served > 500);
  EXPECT_TRUE(dropped > 500);
}
