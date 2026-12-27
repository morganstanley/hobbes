/*
 * The group LeanNetRecord: has the model of the records of a protected
 * session (lean/HobbesCore/NetRecord.lean) checked against
 * NetREPLRecordStream in include/hobbes/netrecord.H.
 *
 * With HOBBES_LEAN_NETRECORD naming a file, it makes streams of records with
 * a protector of the test's (a token is the number of the record, the
 * plaintext with each byte changed, and the sum of those bytes): records as
 * a sender's stream seals them, and records with a byte changed, a length
 * of zero or of more than a token may have, a record sent twice, one whose
 * plaintext is empty or too long, and one cut short. It writes each stream
 * into one end of a socket pair a few bytes at a time, has a
 * NetREPLRecordStream read from the other end between the writes without
 * waiting, for various numbers of bytes, and writes a line of what was done
 *
 *   w:BYTES r:SIZE=BYTES r:SIZE=again w:BYTES r:SIZE=error
 *
 * with the bytes in hex: what was written, and what each read gave. A line
 * ends at the first read that throws, or with a read that says "again"
 * after everything was written.
 *
 * 'difftest --netrecord' has the model make the same reads, and compares.
 */
#include <hobbes/hobbes.H>
#include <hobbes/netrecord.H>
#include "test.H"

#include <cerrno>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <string>
#include <vector>

#include <sys/socket.h>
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

// a token is the record's number (one byte), the plaintext with 0x5a added
// to each byte, and the sum of those bytes. Opening one that is not the next
// record, or whose sum is wrong, throws.
struct Numbered : hobbes::net::NetREPLRecordProtector {
  unsigned int sent = 0, opened = 0;

  static std::string token(unsigned int number, const std::string& plain) {
    std::string r(1, static_cast<char>(number & 0xff));
    unsigned int sum = 0;
    for (char c : plain) {
      const auto b = static_cast<unsigned char>(static_cast<unsigned char>(c) + 0x5a);
      r.push_back(static_cast<char>(b));
      sum += b;
    }
    r.push_back(static_cast<char>(sum & 0xff));
    return r;
  }

  std::string seal(const char* plaintext, size_t size) override {
    return token(this->sent++, std::string(plaintext, size));
  }
  std::string open(const char* tok, size_t size) override {
    if (size < 2 || static_cast<unsigned char>(tok[0]) != (this->opened & 0xff)) {
      throw std::runtime_error("not the next record");
    }
    unsigned int sum = 0;
    std::string r;
    for (size_t i = 1; i + 1 < size; ++i) {
      const auto b = static_cast<unsigned char>(tok[i]);
      sum += b;
      r.push_back(static_cast<char>(static_cast<unsigned char>(b - 0x5a)));
    }
    if (static_cast<unsigned char>(tok[size - 1]) != (sum & 0xff)) {
      throw std::runtime_error("the record was changed");
    }
    ++this->opened;
    return r;
  }
};

struct Maker {
  unsigned int rnd = 13579;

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
  static std::string framed(const std::string& token) {
    const uint32_t n = htonl(static_cast<uint32_t>(token.size()));
    return std::string(reinterpret_cast<const char*>(&n), sizeof(n)) + token;
  }
};

}

TEST(LeanNetRecord, Written) {
  const char* path = std::getenv("HOBBES_LEAN_NETRECORD");
  if (path == nullptr) {
    return;
  }
  std::ofstream out(path);
  EXPECT_TRUE(static_cast<bool>(out));

  Maker m;
  size_t lines = 0, errors = 0, whole = 0;
  for (unsigned int i = 0; i < 3000; ++i) {
    // the stream: some records, most of them as a sender seals them
    hobbes::net::NetREPLRecordStream sender(std::unique_ptr<hobbes::net::NetREPLRecordProtector>(new Numbered()));
    std::string stream, last;
    unsigned int number = 0;
    const bool   big = i % 500 == 499;
    const size_t records = 1 + m.next() % 6;
    for (size_t k = 0; k < records; ++k) {
      const unsigned int how = m.next() % 40;
      std::string f;
      if (how == 0) {
        f = Maker::framed(""); // a length of zero
      } else if (how == 1) {
        const uint32_t n = htonl(static_cast<uint32_t>(hobbes::net::maxNetREPLRecordTokenBytes + 1 + m.next() % 5));
        f = std::string(reinterpret_cast<const char*>(&n), sizeof(n)) + m.bytes(m.next() % 6);
      } else if (how == 2 && !last.empty()) {
        f = last; // a record sent twice
      } else if (how == 3) {
        f = Maker::framed(Numbered::token(number, "")); // a record that opens to nothing
      } else if (how == 4) {
        f = Maker::framed(m.bytes(1 + m.next() % 3)); // a token too short to be one, or wrong
      } else if (how == 5 && big) {
        f = Maker::framed(Numbered::token(number, m.bytes(hobbes::net::maxNetREPLRecordPlaintextBytes + 1 + m.next() % 3)));
      } else {
        const std::string plain = m.bytes(big && k == 0 ? hobbes::net::maxNetREPLRecordPlaintextBytes - m.next() % 2 : 1 + m.next() % (m.next() % 4 == 0 ? 300 : 12));
        f = sender.seal(plain.data(), plain.size());
        ++number;
        if (how == 6) {
          f[m.next() % f.size()] ^= static_cast<char>(1 + m.next() % 255); // a byte changed
        }
      }
      last = f;
      stream += f;
    }
    if (m.next() % 10 == 0) {
      stream = stream.substr(0, m.next() % (stream.size() + 1)); // cut short
    }

    int fds[2];
    EXPECT_TRUE(socketpair(AF_UNIX, SOCK_STREAM, 0, fds) == 0);
    const int sndbuf = 1 << 20;
    setsockopt(fds[0], SOL_SOCKET, SO_SNDBUF, &sndbuf, sizeof(sndbuf));
    hobbes::net::NetREPLRecordStream reader(std::unique_ptr<hobbes::net::NetREPLRecordProtector>(new Numbered()));

    std::vector<char> buf(200000);
    bool   failed = false, again = false;
    size_t at = 0, unread = 0;
    const size_t mostWrite = big ? 30000 : (m.next() % 3 == 0 ? 3 : 40);
    const auto readOnce = [&]() {
      const size_t size = big ? 1 + (m.next() * 5u) % 150000 : 1 + m.next() % (m.next() % 5 == 0 ? 400 : 9);
      out << "r:" << size << "=";
      again = false;
      try {
        const ssize_t n = reader.read(fds[1], buf.data(), size, MSG_DONTWAIT);
        if (n > 0) {
          out << hex(std::string(buf.data(), static_cast<size_t>(n)));
        } else if (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) {
          out << "again";
          again = true;
        } else {
          out << "closed";
          failed = true;
        }
      } catch (std::exception&) {
        out << "error";
        failed = true;
        ++errors;
      }
      out << " ";
    };
    while (!failed && at < stream.size()) {
      const size_t n = std::min<size_t>(stream.size() - at, 1 + m.next() % mostWrite);
      // never more than the socket holds: what is written is read before more is
      if (unread + n < 150000) {
        EXPECT_TRUE(send(fds[0], stream.data() + at, n, 0) == static_cast<ssize_t>(n));
        out << "w:" << hex(stream.substr(at, n)) << " ";
        at += n;
        unread += n;
      }
      const unsigned int reads = unread > 100000 ? 6 : m.next() % 3;
      for (unsigned int k = 0; !failed && k < reads; ++k) {
        readOnce();
        if (again) {
          unread = 0;
        }
      }
    }
    // read what is left
    for (unsigned int k = 0; !failed && k < 100000; ++k) {
      readOnce();
      if (again) {
        break;
      }
    }
    if (!failed) {
      ++whole;
    }
    out << "\n";
    ++lines;
    close(fds[0]);
    close(fds[1]);
  }

  out.flush();
  EXPECT_TRUE(static_cast<bool>(out));
  EXPECT_TRUE(lines == 3000);
  EXPECT_TRUE(errors > 300);
  EXPECT_TRUE(whole > 300);
}
