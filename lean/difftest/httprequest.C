/*
 * The group LeanHttpRequest: has the model of how the HTTP server reads a
 * request (lean/HobbesCore/HttpRequest.lean) checked against the reader in
 * lib/hobbes/events/httpd.C.
 *
 * With HOBBES_LEAN_HTTPREQUEST naming a file, it listens on two loopback
 * ports, one with no authenticator and one with the shared-secret
 * authenticator (header "X-Key", secret "s3cret"), and sends each a few
 * thousand requests over connections of its own, a piece at a time, running
 * the event loop after each piece until the server has read it. The requests
 * are plain ones made at random, and the same cut short at every length, with
 * header names repeated and in mixed case, with whitespace, zero and high
 * bytes, with bare line feeds, with a Content-Length in many forms, with
 * bytes changed at random, and with lines, headers and bodies one under, at
 * and one over each limit. For each it writes a line
 *
 *   LISTENER LIMIT BYTES CUTS ASKED RESULT
 *
 * LISTENER is 'n' or 'a' (with the authenticator), LIMIT the limit on a body
 * there was, BYTES what was sent (hex, '-' for none), CUTS the lengths of the
 * pieces, and ASKED how often the authenticator was called. RESULT is 'W'
 * when the server was still reading after the last piece (and then called no
 * handler when the client closed), 'R' when it closed the connection with no
 * answer, 'U' when it answered 401, and for a request the handler got
 *
 *   H METHOD DOCUMENT NAME:VALUE,... BODY
 *
 * in hex ('-' for nothing), the headers in the order of the map. An 'X' says
 * the exchange went some other way, and agrees with nothing.
 *
 * 'difftest --httprequest' has the model read the same pieces, and compares.
 */
#include <hobbes/events/events.H>
#include <hobbes/events/httpd.H>
#include "test.H"

#include <algorithm>
#include <chrono>
#include <cstdint>
#include <cstdlib>
#include <fstream>
#include <limits>
#include <random>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

#include <cerrno>
#include <fcntl.h>
#include <netinet/in.h>
#include <poll.h>
#include <sys/ioctl.h>
#include <sys/socket.h>
#include <unistd.h>
#if !defined(__APPLE__)
#include <linux/sockios.h>
#endif

using namespace hobbes;

namespace {

struct Seen {
  int         calls = 0;
  HTTPRequest req;
};
void noteRequest(const HTTPRequest& req, int, void* ud) {
  auto* seen = static_cast<Seen*>(ud);
  ++seen->calls;
  seen->req = req;
}

struct Asked {
  HTTPSharedSecret shared;
  int              calls = 0;
  size_t           bodySeen = 0;
};
bool noteAuthenticator(const HTTPRequest& req, void* ud) {
  auto* asked = static_cast<Asked*>(ud);
  ++asked->calls;
  asked->bodySeen += req.data.size();
  return httpSharedSecretAuthenticator(req, &asked->shared);
}

// the server's end of the connection being tested
int acceptedFd = -1;
int noteAccept(int s) {
  acceptedFd = accept(s, nullptr, nullptr);
  return acceptedFd;
}
bool serverClosed() { return acceptedFd != -1 && fcntl(acceptedFd, F_GETFD) == -1; }

// are there bytes the client sent that the server has not read yet?
bool inFlight(int client) {
  int unsent = 0;
#if defined(__APPLE__)
  socklen_t size = sizeof(unsent);
  if (getsockopt(client, SOL_SOCKET, SO_NWRITE, &unsent, &size) != 0) { unsent = 0; }
#else
  if (ioctl(client, SIOCOUTQ, &unsent) != 0) { unsent = 0; }
#endif
  int unread = 0;
  return unsent > 0 || (ioctl(acceptedFd, FIONREAD, &unread) == 0 && unread > 0);
}

void stepOnce() {
  int n = 0;
  stepEventLoop(0, [&n]() { return n++ > 0; });
}
template <typename Done>
bool stepUntil(Done done) {
  const auto deadline = std::chrono::steady_clock::now() + std::chrono::seconds(5);
  while (!done()) {
    if (std::chrono::steady_clock::now() > deadline) { return false; }
    stepOnce();
  }
  return true;
}

int connectTo(int listener) {
  sockaddr_in address = {};
  socklen_t size = sizeof(address);
  int c = socket(AF_INET, SOCK_STREAM, 0);
  if (c < 0 || getsockname(listener, reinterpret_cast<sockaddr*>(&address), &size) != 0 ||
      connect(c, reinterpret_cast<sockaddr*>(&address), sizeof(address)) != 0) {
    throw std::runtime_error("LeanHttpRequest: unable to connect");
  }
#if defined(__APPLE__)
  int on = 1;
  setsockopt(c, SOL_SOCKET, SO_NOSIGPIPE, &on, sizeof(on));
#endif
  fcntl(c, F_SETFL, fcntl(c, F_GETFL) | O_NONBLOCK);
  return c;
}

// what the server sent, once it has closed its end
std::string answer(int c) {
  std::string r;
  char b[512];
  for (;;) {
    pollfd p = {};
    p.fd = c;
    p.events = POLLIN;
    if (poll(&p, 1, 2000) <= 0) { break; }
    const ssize_t n = recv(c, b, sizeof(b), 0);
    if (n > 0) {
      r.append(b, static_cast<size_t>(n));
    } else if (n == 0 || (errno != EAGAIN && errno != EINTR)) {
      break;
    }
  }
  return r;
}

std::string hex(const char* b, size_t n) {
  static const char digits[] = "0123456789abcdef";
  std::string r;
  for (size_t i = 0; i < n; ++i) {
    const auto c = static_cast<unsigned char>(b[i]);
    r += digits[c >> 4];
    r += digits[c & 15];
  }
  return r;
}
std::string hex(const std::string& s) { return hex(s.data(), s.size()); }
std::string orDash(const std::string& s) { return s.empty() ? "-" : s; }

struct Harness {
  int           plain = -1;
  int           authd = -1;
  Seen          seen;
  Asked         asked;
  std::ofstream out;
  size_t        lines = 0, waiting = 0, refused = 0, unauthorized = 0, handled = 0, odd = 0;
  std::mt19937  rng{20261231};

  size_t pick(size_t n) { return static_cast<size_t>(rng()) % n; }

  // send the bytes in pieces of these lengths, and say what the server did
  void exchange(bool withAuth, const std::string& bytes, const std::vector<size_t>& cuts) {
    seen = Seen();
    asked.calls = 0;
    acceptedFd = -1;
    const int c = connectTo(withAuth ? authd : plain);
    std::string result = "X";
    bool ok = stepUntil([]() { return acceptedFd != -1; });
    size_t at = 0;
    for (size_t n : cuts) {
      const size_t end = at + n;
      while (ok && at < end && !serverClosed()) {
#if defined(__APPLE__)
        const ssize_t m = send(c, bytes.data() + at, end - at, 0);
#else
        const ssize_t m = send(c, bytes.data() + at, end - at, MSG_NOSIGNAL);
#endif
        if (m > 0) {
          at += static_cast<size_t>(m);
        } else if (errno == EAGAIN || errno == EINTR) {
          stepOnce();
        } else {
          break;
        }
      }
      at = end;
      ok = ok && stepUntil([c]() { return serverClosed() || !inFlight(c); });
    }
    if (!ok) {
      // (left as X)
    } else if (seen.calls > 0) {
      if (seen.calls == 1) {
        std::string hs;
        for (const auto& h : seen.req.headers) {
          hs += (hs.empty() ? "" : ",") + hex(h.first) + ":" + hex(h.second);
        }
        result = "H " + orDash(hex(seen.req.method)) + " " + orDash(hex(seen.req.document)) + " " +
                 orDash(hs) + " " + orDash(hex(seen.req.data.data(), seen.req.data.size()));
        ++handled;
      }
    } else if (serverClosed()) {
      const std::string a = answer(c);
      if (a.empty()) {
        result = "R";
        ++refused;
      } else if (a == "HTTP/1.1 401 Unauthorized\r\nContent-Type: text/plain\r\n"
                      "Content-Length: 14\r\nConnection: close\r\n\r\nUnauthorized.\n") {
        result = "U";
        ++unauthorized;
      }
    } else {
      shutdown(c, SHUT_WR);
      if (stepUntil(&serverClosed) && seen.calls == 0 && answer(c).empty()) {
        result = "W";
        ++waiting;
      }
    }
    close(c);
    if (result == "X") { ++odd; }
    ++lines;
    std::string cs;
    for (size_t n : cuts) { cs += (cs.empty() ? "" : ",") + std::to_string(n); }
    out << (withAuth ? "a " : "n ") << maxHTTPRequestBodyBytes() << " " << orDash(hex(bytes)) << " "
        << orDash(cs) << " " << asked.calls << " " << result << "\n";
  }

  // a way to cut n bytes into pieces
  std::vector<size_t> cut(size_t n, size_t how) {
    std::vector<size_t> r;
    if (n == 0) { return r; }
    size_t most = 0; // the longest piece, or 0 for two pieces
    switch (how % 5) {
    case 0: r.push_back(n); return r;
    case 1: most = n <= 400 ? 1 : 1024; break;
    case 2: break;
    case 3: most = n <= 3000 ? 17 : 3000; break;
    default: most = 1025; break;
    }
    if (most == 0) {
      const size_t k = pick(n + 1);
      if (k > 0) { r.push_back(k); }
      if (k < n) { r.push_back(n - k); }
      return r;
    }
    for (size_t at = 0; at < n;) {
      const size_t k = std::min(n - at, (how % 5 == 3) ? 1 + pick(most) : most);
      r.push_back(k);
      at += k;
    }
    return r;
  }

  // on one listener or the other, cut in two of the ways
  void one(bool withAuth, const std::string& bytes, size_t how) { exchange(withAuth, bytes, cut(bytes.size(), how)); }
  void both(const std::string& bytes, size_t how) {
    one(false, bytes, how);
    one(true, bytes, how + 1 + pick(4));
  }
  void all(bool withAuth, const std::string& bytes) {
    for (size_t how = 0; how < 5; ++how) { one(withAuth, bytes, how); }
  }
};

using Headers = std::vector<std::pair<std::string, std::string>>;

std::string request(const std::string& method, const std::string& document, const Headers& hs,
                    const std::string& body, const std::string& eol = "\r\n") {
  std::string r = method + " " + document + " HTTP/1.1" + eol;
  for (const auto& h : hs) { r += h.first + ": " + h.second + eol; }
  return r + eol + body;
}

const std::pair<std::string, std::string> key("X-Key", "s3cret");

} // namespace

TEST(LeanHttpRequest, Read) {
  const char* path = std::getenv("HOBBES_LEAN_HTTPREQUEST");
  if (path == nullptr) {
    return;
  }
  Harness h;
  h.out.open(path);
  EXPECT_TRUE(static_cast<bool>(h.out));
  h.asked.shared = HTTPSharedSecret{"X-Key", "s3cret"};
  const size_t limit = maxHTTPRequestBodyBytes();
  const AcceptConnectionFn accepting = setAcceptConnection(&noteAccept);
  h.plain = installHTTPD(0, &noteRequest, &h.seen);
  h.authd = installHTTPD("127.0.0.1", 0, &noteRequest, &h.seen, &noteAuthenticator, &h.asked);

  const std::vector<std::string> methods = {"GET", "POST", "PUT", "x"};
  const std::vector<std::string> names = {"Host", "Accept", "X-Trace", "User-Agent", "a", "Content-Type", "X-Key2"};
  const auto word = [&h](size_t most, const std::string& alphabet) {
    std::string r;
    for (size_t n = h.pick(most + 1); n > 0; --n) { r += alphabet[h.pick(alphabet.size())]; }
    return r;
  };
  const std::string plainChars = "abcXYZ019/_.-=&%";
  // a request written in the plain way, with the key or without
  const auto plainRequest = [&](bool withKey) {
    Headers hs;
    size_t first = h.pick(names.size());
    for (size_t n = h.pick(4); n > 0; --n) {
      const std::string inner = word(8, plainChars + " ,:");
      hs.emplace_back(names[first++ % names.size()], inner.empty() ? inner : "v" + inner + "w");
    }
    if (withKey) { hs.insert(hs.begin() + static_cast<long>(h.pick(hs.size() + 1)), key); }
    std::string body;
    for (size_t n = h.pick(3) == 0 ? 0 : h.pick(40); n > 0; --n) { body += static_cast<char>(h.pick(256)); }
    if (!body.empty() || h.pick(2) == 0) { hs.emplace_back("Content-Length", std::to_string(body.size())); }
    return request(methods[h.pick(methods.size())], "/" + word(12, plainChars), hs, body);
  };

  // plain requests, and each cut short at every length
  for (size_t i = 0; i < 300; ++i) {
    h.one(i % 2 == 1, plainRequest(i % 4 != 3), i);
  }
  for (size_t i = 0; i < 6; ++i) {
    const std::string r = plainRequest(i % 3 != 2);
    for (size_t n = 0; n <= r.size(); ++n) {
      h.exchange(i % 2 == 1, r.substr(0, n), h.cut(n, n % 2 == 0 ? 0 : 2));
    }
  }
  // header names repeated and in mixed case, the key among them
  for (const std::string a : {"X-Key", "x-key", "X-KEY", "X-Kez", "X-Key ", "Accept"}) {
    for (const std::string b : {"", "X-Key", "x-KEY", "Accept", "ACCEPT", "accept"}) {
      for (const std::string v : {"s3cret", "s3creT", "s3cre", "s3cret!", ""}) {
        Headers hs = {{a, v}};
        if (!b.empty()) { hs.emplace_back(b, "s3cret"); }
        hs.emplace_back("accept", "z");
        h.both(request("GET", "/", hs, ""), h.pick(5));
      }
    }
  }
  // whitespace, zero and high bytes around and inside a value and a name
  const std::vector<std::string> spaces = {"", " ", "\t", "\r", "\v", "\f", std::string(1, '\0'), "\xa0", "\x85", "\xff", " \t ", "a b"};
  for (const std::string& before : spaces) {
    for (const std::string& after : spaces) {
      const std::string lines = "X-Key:" + before + "s3cret" + after + "\r\nN" + after + ":" + before + "\r\n" +
                                before + "M: " + after + "v" + before + "\r\n\r\n";
      h.both("GET / HTTP/1.1\r\n" + lines, h.pick(5));
      h.one(false, "G" + before + "T /" + after + " HTTP/1.1" + before + "\n" + lines, h.pick(5));
    }
  }
  // bare line feeds, carriage returns alone, lines with no colon, no lines
  for (const std::string a : {"\r\n", "\n", "\r", "\r\r\n", "\n\r", ""}) {
    for (const std::string b : {"\r\n", "\n", "\r", "\r\r\n", "\rx", ""}) {
      for (const std::string hs : {"", "X-Key: s3cret", "X-Key: s3cret\nContent-Length: 2", "no colon", ": v", "a:b:c"}) {
        h.both("POST /d HTTP/1.1" + a + hs + (hs.empty() ? "" : a) + b + "hello", h.pick(5));
      }
    }
  }
  for (const std::string r : {"", "\n", "\n\n", "\r\n\r\n", "GET\n\n", "GET /\n\n", " \n\n", "  \n\n", "   \n\n", "GET  HTTP/1.1\n\n", "GET / \nX-Key:s3cret\n\n"}) {
    h.all(false, r);
    h.all(true, r);
  }
  // Content-Length in many forms, once and twice, with a body of five bytes
  const std::vector<std::string> numbers = {
      "5", "05", "005", "+5", "-5", "-0", "-1", "5 ", " 5", "5\t", "5 5", "5,5", "5, 5", "0x5", "5a", "a5", "", " ", "0",
      "00", "4", "6", "1e1", "5.0", std::string("5\0", 2), std::string("\0005", 2), std::string("5\0005", 3), "\xb5", "5\xff",
      "18446744073709551615", "18446744073709551616", "18446744073709551620", "99999999999999999999999",
      "00000000000000000000000005", "67108864", "67108865", "/", ":", "5\r"};
  for (const std::string& n : numbers) {
    for (const std::string name : {"Content-Length", "content-length", "CONTENT-LENGTH", "Content-Length ", "Content_Length"}) {
      h.both(request("POST", "/p", {key, {name, n}}, "hello"), h.pick(5));
    }
    for (const std::string& m : {std::string("5"), n}) {
      h.both(request("POST", "/p", {{"Content-Length", n}, key, {"content-length", m}}, "hello"), h.pick(5));
    }
  }
  // bytes changed, added and taken away at random
  const std::string hostile = std::string(" :\r\n\t,aA05-\xff\x80", 14) + std::string(1, '\0');
  for (size_t i = 0; i < 1500; ++i) {
    std::string r = plainRequest(i % 4 != 3);
    for (size_t n = 1 + h.pick(3); n > 0 && !r.empty(); --n) {
      const size_t at = h.pick(r.size());
      const char c = hostile[h.pick(hostile.size())];
      switch (h.pick(3)) {
      case 0: r[at] = c; break;
      case 1: r.insert(at, 1, c); break;
      default: r.erase(at, 1); break;
      }
    }
    h.one(i % 2 == 1, r, i / 2);
  }
  // a request line one under, at and one over its limit
  for (const size_t n : {8191U, 8192U, 8193U}) {
    h.all(false, "GET /" + std::string(n - 15, 'd') + " HTTP/1.1\n\n");
    h.all(true, std::string(n - 12, 'M') + " / HTTP/1.1\nX-Key: s3cret\n\n");
    h.all(false, "GET / " + std::string(n - 7, 'v') + "\n\r\n");
    h.all(false, std::string(n - 1, 'M') + "\n");
    h.all(false, "GET " + std::string(n - 5, 'd') + "\n");
  }
  // headers one under, at and one over the limit on their bytes
  for (const size_t n : {65535U, 65536U, 65537U}) {
    h.all(false, "GET / HTTP/1.1\r\nA: " + std::string(n - 6, 'v') + "\r\n\r\n");
    h.all(false, "GET / HTTP/1.1\nA:" + std::string(n - 4, ' ') + "\n\n");
    h.all(true, "GET / HTTP/1.1\nX-Key: s3cret\n" + std::string(n - 18, 'n') + ": \n\n");
    h.all(false, "GET / HTTP/1.1\n" + std::string(n, 'n'));
    std::string many;
    for (size_t i = 0; i < 63; ++i) { many += "h" + std::to_string(10 + i) + ":" + std::string(1019, 'v') + "\n"; }
    h.all(false, "GET / HTTP/1.1\n" + many + "last:" + std::string(n - 63 * 1024 - 7, 'v') + "\n\nrest");
  }
  // 99, 100 and 101 headers, of different names and of one
  for (const size_t n : {99U, 100U, 101U}) {
    std::string differ, same;
    for (size_t i = 0; i < n; ++i) {
      differ += "h" + std::to_string(i) + ": " + std::to_string(i) + "\r\n";
      same += (i % 2 == 0 ? "Same: " : "SAME:") + std::to_string(i) + "\r\n";
    }
    h.all(false, "GET / HTTP/1.1\r\n" + differ + "\r\n");
    h.all(true, "GET / HTTP/1.1\r\nX-Key: s3cret\r\n" + same.substr(0, same.size() - 2) + "\n\r\n");
    h.all(false, "GET / HTTP/1.1\r\n" + same + "\r\n");
  }
  // bodies one under, at and one over the limit on a body, and over and
  // under what they declare
  for (const size_t max : {size_t(0), size_t(1), size_t(16), size_t(1500), std::numeric_limits<size_t>::max()}) {
    setMaxHTTPRequestBodyBytes(max);
    for (const size_t k : {size_t(0), size_t(1), size_t(2), size_t(11)}) {
      if (max == 0 && k == 0) { continue; }
      const size_t declared = max - 1 + k;
      const bool wraps = max == std::numeric_limits<size_t>::max() && k >= 2;
      const std::string d = wraps ? "1844674407370955" + std::to_string(1614 + k) : std::to_string(declared);
      for (const size_t sent : {declared - 1, declared, declared + 3, size_t(0)}) {
        const std::string body(sent > 2000 ? 7 : sent, 'b');
        h.both(request("PUT", "/b", {{"Content-Length", d}, key}, body), h.pick(5));
      }
    }
  }
  setMaxHTTPRequestBodyBytes(limit);

  unregisterEventHandler(h.plain);
  close(h.plain);
  unregisterEventHandler(h.authd);
  close(h.authd);
  setAcceptConnection(accepting);
  h.out.close();
  EXPECT_TRUE(static_cast<bool>(h.out));
  EXPECT_EQ(h.odd, size_t(0));
  EXPECT_EQ(h.asked.bodySeen, size_t(0));
  EXPECT_TRUE(h.lines > 4000);
  EXPECT_TRUE(h.waiting > 300 && h.refused > 300 && h.unauthorized > 300 && h.handled > 600);
}
