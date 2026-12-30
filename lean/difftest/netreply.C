/*
 * The group LeanNetReply: has the model of a client's reading of replies
 * (lean/HobbesCore/NetReply.lean) checked against io<T>::read and
 * io<T>::accum in include/hobbes/net.H.
 *
 * With HOBBES_LEAN_NETREPLY naming a file, it makes values of some types (a
 * string, arrays of numbers, an array of strings, a map, a variant and a
 * structure), has io<T>::write write each as a reply, and then has a client
 * read the reply, each of its beginnings, the reply with bytes after it, and
 * copies with a length, a count or a tag changed, from a socket whose other
 * end is closed after the bytes. For a read that waits it writes a line
 *
 *   B TYPE | HEX | ok VALUE LEFT SIZE
 *   B TYPE | HEX | closed LEFT SIZE
 *   B TYPE | HEX | refused LEFT SIZE
 *
 * with the bytes io<T>::write writes for the value read, how many bytes of
 * the reply were left unread, and the size the string or array of numbers
 * read into was left with ("-" for another type). For a read by accum, with
 * the reply written to the socket in parts and accum called once after each
 * part and then, with the other end closed, until it is done, a line
 *
 *   A TYPE | HEX,HEX,... | ok VALUE LEFT SIZE CALLS
 *
 * (or closed, or refused) with the parts ("-" for none) and the calls made.
 * For the reply to a definition (defineRPCs) it writes
 *
 *   D HEX | ok LEFT
 *   D HEX | err TEXT LEFT
 *   D HEX | closed LEFT
 *
 * A TYPE is written as the model has it: "p K" for a number of K bytes,
 * "s CAP" for a string, "a K CAP" for an array of numbers, "v CAP TYPE" for
 * another array, "m TYPE TYPE" for a map, "P TYPE TYPE" for two fields in
 * turn, and "V TYPE REST" and "." for a variant's constructors, where CAP is
 * the max_size() of the container.
 *
 * 'difftest --netreply' has the model read the same bytes, and compares.
 */
#include <hobbes/hobbes.H>
#include <hobbes/net.H>
#include "test.H"

#include <cstdlib>
#include <cstring>
#include <fstream>
#include <map>
#include <string>
#include <thread>
#include <vector>
#include <sys/socket.h>
#include <unistd.h>

namespace {

DEFINE_STRUCT(ReplyRec, (int32_t, id), (std::string, name), (std::vector<int64_t>, xs));
using ReplyVar = hobbes::variant<int32_t, std::string, std::vector<int64_t>>;
using Fields = std::vector<std::pair<size_t, size_t>>; // where a length, count or tag is, and its width

std::string hex(const std::string& s) {
  static const char* ds = "0123456789abcdef";
  std::string r;
  r.reserve(s.size() * 2);
  for (char c : s) {
    const auto b = static_cast<unsigned char>(c);
    r.push_back(ds[b >> 4]);
    r.push_back(ds[b & 0x0f]);
  }
  return r;
}

// what is left to read from a socket (until its other end closes, or, for a
// socket that is not waited on, until there is nothing)
std::string drain(int fd) {
  std::string r;
  char buf[4096];
  for (;;) {
    const ssize_t n = recv(fd, buf, sizeof(buf), 0);
    if (n <= 0) {
      if (n < 0 && errno == EINTR) continue;
      return r;
    }
    r.append(buf, static_cast<size_t>(n));
  }
}

void sendAll(int fd, const std::string& b) {
  size_t i = 0;
  while (i < b.size()) {
    const ssize_t n = send(fd, b.data() + i, b.size() - i, HNET_SEND_FLAGS);
    if (n <= 0) return;
    i += static_cast<size_t>(n);
  }
}

// the bytes io<T>::write writes
template <typename T>
std::string written(const T& x) {
  int fds[2];
  if (socketpair(AF_UNIX, SOCK_STREAM, 0, fds) != 0) return "";
  std::thread w([&]() {
    try { hobbes::net::io<T>::write(hobbes::net::NetREPLSocket(fds[0]), x); } catch (std::exception&) { }
    shutdown(fds[0], SHUT_WR);
  });
  const std::string r = drain(fds[1]);
  w.join();
  close(fds[0]);
  close(fds[1]);
  return r;
}

std::string failure(const std::exception& e) {
  const std::string m = e.what();
  if (m.find("closed session prematurely") != std::string::npos) return "closed";
  if (m.find("variant tag") == 0) return "refused";
  return "error";
}

std::string topSize(const std::string& x) { return std::to_string(x.size()); }
template <typename U>
std::string topSize(const std::vector<U>& x) { return hobbes::net::io<U>::can_memcpy ? std::to_string(x.size()) : "-"; }
template <typename T>
std::string topSize(const T&) { return "-"; }

struct Maker {
  unsigned int rnd = 24680;
  size_t lines = 0, ok = 0, closed = 0, refused = 0;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }
  std::string bytes(size_t n) {
    std::string r;
    for (size_t i = 0; i < n; ++i) r.push_back(static_cast<char>(next() & 0xff));
    return r;
  }
  void count(const std::string& kind) {
    ++this->lines;
    if (kind == "closed") ++this->closed; else if (kind == "refused") ++this->refused; else if (kind.compare(0, 2, "ok") == 0) ++this->ok;
  }

  // a read that waits, of a reply whose sender closes after it
  template <typename T>
  void blocking(std::ostream& out, const std::string& ty, const std::string& reply) {
    int fds[2];
    EXPECT_TRUE(socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
    std::thread feed([&]() { sendAll(fds[0], reply); shutdown(fds[0], SHUT_WR); });
    T x;
    std::string kind;
    try {
      hobbes::net::io<T>::read(hobbes::net::NetREPLSocket(fds[1]), &x);
      kind = "ok";
    } catch (std::length_error&) {
      kind = "refused";
    } catch (std::exception& e) {
      kind = failure(e);
    }
    const size_t left = drain(fds[1]).size();
    feed.join();
    close(fds[0]);
    close(fds[1]);
    out << "B " << ty << " | " << hex(reply) << " | " << kind << (kind == "ok" ? " " + hex(written(x)) : "")
        << " " << left << " " << topSize(x) << "\n";
    count(kind);
  }

  // a read by accum, of a reply that arrives in parts
  template <typename T>
  void partial(std::ostream& out, const std::string& ty, const std::string& reply, size_t mostPart) {
    int fds[2];
    EXPECT_TRUE(socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
    hobbes::net::setBlockingBit(fds[1], false);
    const hobbes::net::NetREPLSocket s(fds[1]);
    typename hobbes::net::io<T>::async_read_state st;
    hobbes::net::io<T>::prepare(&st);
    T x;
    std::string kind;
    size_t calls = 0;
    const auto call = [&]() {
      ++calls;
      try {
        if (hobbes::net::io<T>::accum(s, &st, &x)) kind = "ok";
      } catch (std::length_error&) {
        kind = "refused";
      } catch (std::exception& e) {
        kind = failure(e);
      }
    };
    out << "A " << ty << " | ";
    size_t at = 0, parts = 0;
    while (kind.empty() && at < reply.size()) {
      // (a part of no bytes is a call that finds nothing to read)
      const size_t n = next() % 7 == 0 ? 0 : std::min<size_t>(reply.size() - at, 1 + next() % mostPart);
      out << (parts++ == 0 ? "" : ",") << hex(reply.substr(at, n));
      sendAll(fds[0], reply.substr(at, n));
      at += n;
      call();
    }
    if (parts == 0) out << "-";
    shutdown(fds[0], SHUT_WR);
    // (a value that is sent as no bytes takes a call and no byte: a count
    // names a step of them at most, twice over for the pairs of a map)
    const size_t idle = 2 * (hobbes::net::maxClaimedLengthStepBytes + 1);
    for (size_t k = 0; kind.empty() && k < reply.size() + 3 + idle; ++k) call();
    EXPECT_TRUE(!kind.empty());
    const size_t left = drain(fds[1]).size();
    close(fds[0]);
    close(fds[1]);
    out << " | " << kind << (kind == "ok" ? " " + hex(written(x)) : "") << " " << left << " " << topSize(x)
        << " " << calls << "\n";
    count(kind);
  }

  // a value's reply, its beginnings, and copies with a length changed
  template <typename T>
  void cases(std::ostream& out, const std::string& ty, const T& x, const Fields& fields, size_t capA, size_t capB) {
    const std::string reply = written(x);
    const bool big = reply.size() > 4000;
    const size_t mostPart = big ? 1500 : 1 + next() % 40;
    blocking<T>(out, ty, reply);
    partial<T>(out, ty, reply, mostPart);
    if (big) {
      for (size_t cut : { size_t(8), size_t(65536 + 8), size_t(65536 + 9), reply.size() - 1 }) {
        blocking<T>(out, ty, reply.substr(0, cut));
      }
      partial<T>(out, ty, reply.substr(0, reply.size() - 1), mostPart);
    } else {
      for (size_t n = 0; n < reply.size(); ++n) {
        if (reply.size() <= 60 || next() % (reply.size() / 40 + 1) == 0) {
          blocking<T>(out, ty, reply.substr(0, n));
          if (next() % 4 == 0) partial<T>(out, ty, reply.substr(0, n), mostPart);
        }
      }
      blocking<T>(out, ty, reply + bytes(1 + next() % 5));
      partial<T>(out, ty, reply + bytes(1 + next() % 5), mostPart);
    }
    for (const auto& f : fields) {
      uint64_t was = 0;
      std::memcpy(&was, &reply[f.first], f.second);
      // what is left of the reply after this length
      const uint64_t left = reply.size() - f.first - f.second;
      const uint64_t one = 1;
      for (uint64_t v : { uint64_t(0), one, uint64_t(2), uint64_t(3), uint64_t(4), was + 1, was - 1, left, left + 1, left - 1,
                          left / 8, left / 8 + 1, one << 31, one << 32, (one << 32) - 1, uint64_t(capA), uint64_t(capA) + 1,
                          uint64_t(capB), uint64_t(capB) + 1, one << 63, (one << 63) + was, ~uint64_t(0) }) {
        std::string c = reply;
        std::memcpy(&c[f.first], &v, f.second);
        if (big) c = c.substr(0, 300);
        blocking<T>(out, ty, c);
        partial<T>(out, ty, c, mostPart);
      }
    }
  }

  // the reply to a definition
  void defined(std::ostream& out, const std::string& reply) {
    int fds[2];
    EXPECT_TRUE(socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
    std::thread feed([&]() { sendAll(fds[0], reply); shutdown(fds[0], SHUT_WR); });
    hobbes::net::RPCDefs ds;
    ds.push_back(hobbes::net::RPCDef(7, "x"));
    const std::string intro = "While trying to define 'x' with id=7: ";
    std::string kind;
    try {
      hobbes::net::defineRPCs(hobbes::net::NetREPLSocket(fds[1]), ds);
      kind = "ok";
    } catch (std::exception& e) {
      const std::string m = e.what();
      kind = m.compare(0, intro.size(), intro) == 0 ? "err " + hex(m.substr(intro.size())) : failure(e);
    }
    const size_t left = drain(fds[1]).size();
    feed.join();
    close(fds[0]);
    close(fds[1]);
    out << "D " << hex(reply) << " | " << kind << " " << left << "\n";
    count(kind.compare(0, 3, "err") == 0 ? "ok" : kind);
  }
};

} // namespace

TEST(LeanNetReply, Written) {
  const char* path = std::getenv("HOBBES_LEAN_NETREPLY");
  if (path == nullptr || *path == '\0') {
    return;
  }
  std::ofstream out(path);
  EXPECT_TRUE(static_cast<bool>(out));

  Maker m;
  const size_t capS  = std::string().max_size();
  const size_t capA8 = std::vector<int64_t>().max_size();
  const size_t capA1 = std::vector<uint8_t>().max_size();
  const size_t capVS = std::vector<std::string>().max_size();
  const std::string tyS  = "s " + std::to_string(capS);
  const std::string tyA8 = "a 8 " + std::to_string(capA8);
  const std::string tyA1 = "a 1 " + std::to_string(capA1);
  const std::string tyVS = "v " + std::to_string(capVS) + " " + tyS;
  const std::string tyM  = "m p 4 " + tyS;
  const std::string tyV  = "V p 4 V " + tyS + " V " + tyA8 + " .";
  const std::string tyR  = "P p 4 P " + tyS + " " + tyA8;

  const auto str = [&]() { return m.bytes(m.next() % 4 == 0 ? 0 : m.next() % 13); };
  const auto nums = [&]() {
    std::vector<int64_t> r;
    for (size_t n = m.next() % 6; n != 0; --n) r.push_back((static_cast<int64_t>(m.next()) << 40) ^ (m.next() * 7919));
    return r;
  };

  for (unsigned int i = 0; i < 12; ++i) {
    m.cases<std::string>(out, tyS, str(), {{0, 8}}, capS, capA8);
    m.cases<std::vector<int64_t>>(out, tyA8, nums(), {{0, 8}}, capA8, capS);
    const std::string raw = str();
    m.cases<std::vector<uint8_t>>(out, tyA1, std::vector<uint8_t>(raw.begin(), raw.end()), {{0, 8}}, capA1, capA8);

    std::vector<std::string> ss;
    for (size_t n = m.next() % 5; n != 0; --n) ss.push_back(str());
    m.cases<std::vector<std::string>>(out, tyVS, ss, ss.empty() ? Fields{{0, 8}} : Fields{{0, 8}, {8, 8}}, capVS, capS);

    std::map<int32_t, std::string> mp;
    for (size_t n = m.next() % 5; n != 0; --n) mp[static_cast<int32_t>(m.next())] = str();
    m.cases<std::map<int32_t, std::string>>(out, tyM, mp, mp.empty() ? Fields{{0, 8}} : Fields{{0, 8}, {12, 8}}, capS, capA8);

    ReplyVar v;
    switch (i % 3) {
    case 0:  v = ReplyVar(static_cast<int32_t>(m.next())); break;
    case 1:  v = ReplyVar(str()); break;
    default: v = ReplyVar(nums()); break;
    }
    m.cases<ReplyVar>(out, tyV, v, i % 3 == 0 ? Fields{{0, 4}} : Fields{{0, 4}, {4, 8}}, capS, capA8);

    ReplyRec r;
    r.id   = static_cast<int32_t>(m.next());
    r.name = str();
    r.xs   = nums();
    m.cases<ReplyRec>(out, tyR, r, {{4, 8}, {12 + r.name.size(), 8}}, capS, capA8);
  }
  // a map of maps, and replies where a key comes twice (written as the
  // array of pairs they are): each pair is read into a value of its own, and
  // the later pair of a key is the one kept
  using Inner = std::map<int32_t, std::string>;
  using Outer = std::map<int32_t, Inner>;
  const std::string tyMM = "m p 4 " + tyM;
  for (unsigned int i = 0; i < 6; ++i) {
    Outer mm;
    for (size_t n = m.next() % 4; n != 0; --n) {
      Inner& in = mm[static_cast<int32_t>(m.next())];
      for (size_t k = m.next() % 4; k != 0; --k) in[static_cast<int32_t>(m.next() % 5)] = str();
    }
    m.cases<Outer>(out, tyMM, mm, mm.empty() ? Fields{{0, 8}} : Fields{{0, 8}, {12, 8}}, capS, capA8);

    std::vector<std::pair<int32_t, std::string>> twice;
    for (size_t n = 2 + m.next() % 4; n != 0; --n) twice.push_back(std::make_pair(static_cast<int32_t>(m.next() % 3), str()));
    const std::string twiceReply = written(twice);
    m.blocking<Inner>(out, tyM, twiceReply);
    m.partial<Inner>(out, tyM, twiceReply, 1 + m.next() % 9);

    std::vector<std::pair<int32_t, Inner>> twiceIn;
    for (size_t n = 2 + m.next() % 3; n != 0; --n) {
      Inner in;
      for (size_t k = m.next() % 3; k != 0; --k) in[static_cast<int32_t>(m.next() % 4)] = str();
      twiceIn.push_back(std::make_pair(static_cast<int32_t>(m.next() % 2), in));
    }
    const std::string twiceInReply = written(twiceIn);
    m.blocking<Outer>(out, tyMM, twiceInReply);
    m.partial<Outer>(out, tyMM, twiceInReply, 1 + m.next() % 9);
  }

  // values that are sent as no bytes: their count is all that is sent of
  // them, and it is read up to one step of a read and refused past it
  using Units     = std::vector<hobbes::unit>;
  using UnitPairs = std::vector<std::pair<hobbes::unit, hobbes::unit>>;
  using UnitMap   = std::map<hobbes::unit, hobbes::unit>;
  const std::string tyU  = "v " + std::to_string(Units().max_size()) + " p 0";
  const std::string tyUP = "v " + std::to_string(UnitPairs().max_size()) + " P p 0 p 0";
  const std::string tyUM = "m p 0 p 0";
  const size_t unitStep = hobbes::net::maxClaimedLengthStepBytes;
  const size_t pairStep = hobbes::net::maxClaimedLengthStepBytes / 2;
  for (size_t n : { size_t(0), size_t(1), size_t(3), size_t(6) }) {
    m.cases<Units>(out, tyU, Units(n), {{0, 8}}, 7, Units().max_size());
    m.cases<UnitPairs>(out, tyUP, UnitPairs(n), {{0, 8}}, 7, UnitPairs().max_size());
    UnitMap um;
    if (n != 0) um[hobbes::unit()] = hobbes::unit();
    m.cases<UnitMap>(out, tyUM, um, {{0, 8}}, 7, capS);
  }
  for (size_t over : { size_t(0), size_t(1), size_t(2) }) {
    // (one step of them less one, one step, and one more than a step)
    const std::string units = written(static_cast<size_t>(unitStep + over - 1));
    const std::string pairs = written(static_cast<size_t>(pairStep + over - 1));
    m.blocking<Units>(out, tyU, units);
    m.partial<Units>(out, tyU, units, 8);
    m.blocking<UnitPairs>(out, tyUP, pairs);
    m.partial<UnitPairs>(out, tyUP, pairs, 8);
    m.blocking<UnitMap>(out, tyUM, pairs);
    m.partial<UnitMap>(out, tyUM, pairs, 8);
  }

  // values that take more than one step of room
  m.cases<std::string>(out, tyS, m.bytes(70000), {{0, 8}}, capS, capA8);
  m.cases<std::vector<int64_t>>(out, tyA8, std::vector<int64_t>(9000, 0x0102030405060708LL), {{0, 8}}, capA8, capS);

  // replies to a definition: accepted, refused with a reason, and cut short
  for (unsigned int i = 0; i < 40; ++i) {
    // (the reason is read back out of an exception's text, which ends at a zero)
    std::string reason = m.bytes(m.next() % 20);
    for (char& c : reason) { if (c == '\0') c = 'z'; }
    const std::string why = written(reason);
    const std::string refusal = std::string(1, '\0') + why;
    m.defined(out, std::string(1, static_cast<char>(1 + m.next() % 255)) + m.bytes(m.next() % 4));
    for (size_t n = 0; n <= refusal.size(); ++n) m.defined(out, refusal.substr(0, n));
    m.defined(out, refusal + m.bytes(1 + m.next() % 4));
    for (uint64_t v : { uint64_t(0), uint64_t(why.size() - 8 + 1), uint64_t(1) << 31, uint64_t(1) << 63, ~uint64_t(0) }) {
      std::string c = refusal;
      std::memcpy(&c[1], &v, sizeof(v));
      m.defined(out, c);
    }
  }

  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
  EXPECT_TRUE(m.lines > 9000);
  EXPECT_TRUE(m.ok > 1500);
  EXPECT_TRUE(m.closed > 3000);
  EXPECT_TRUE(m.refused > 300);
}
