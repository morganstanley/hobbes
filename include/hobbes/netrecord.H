/*
 * Optional record protection for an authenticated net REPL connection.
 */

#ifndef HOBBES_NETRECORD_H_INCLUDED
#define HOBBES_NETRECORD_H_INCLUDED

#include <algorithm>
#include <arpa/inet.h>
#include <cerrno>
#include <cstdint>
#include <cstring>
#include <memory>
#include <stdexcept>
#include <string>
#include <sys/socket.h>
#include <utility>

namespace hobbes { namespace net {

constexpr size_t maxNetREPLRecordPlaintextBytes = 64 * 1024;
constexpr size_t maxNetREPLRecordTokenBytes = 1024 * 1024;

// One instance per connection, with independent state for each direction.
// A provider protects outgoing plaintext and verifies incoming tokens before
// returning any plaintext. Throw on any error, including replay or a missing
// security property required by the negotiated mechanism. These methods also
// run on the server event loop and must be bounded and do no socket I/O.
struct NetREPLRecordProtector {
  virtual ~NetREPLRecordProtector() = default;
  virtual std::string seal(const char* plaintext, size_t size) = 0;
  virtual std::string open(const char* token, size_t size) = 0;
};

// Internal stream adapter. A record is a network-order uint32 length followed
// by that many provider token bytes. Only complete, verified records contribute
// to the existing byte stream. The adapter borrows its socket.
class NetREPLRecordStream {
public:
  explicit NetREPLRecordStream(std::unique_ptr<NetREPLRecordProtector> protector)
    : protector(std::move(protector)) {
    if (!this->protector) {
      throw std::invalid_argument("A protected net REPL stream requires a record protector");
    }
  }

  std::string seal(const char* data, size_t size) {
    if (size == 0 || size > maxNetREPLRecordPlaintextBytes) {
      throw std::runtime_error("Invalid outgoing net REPL plaintext size");
    }
    const std::string token = protector->seal(data, size);
    if (token.empty() || token.size() > maxNetREPLRecordTokenBytes) {
      throw std::runtime_error("Invalid outgoing net REPL record size");
    }
    const uint32_t count = htonl(static_cast<uint32_t>(token.size()));
    std::string frame(reinterpret_cast<const char*>(&count), sizeof(count));
    frame.append(token);
    return frame;
  }

  // Like recv(), including EAGAIN on a partial nonblocking record. Never read
  // past one record, so records waiting in the socket still trigger polling.
  ssize_t read(int fd, void* data, size_t size, int flags) {
    if (size == 0) return 0;
    if (!hasPlaintext()) {
      ssize_t n = fill(fd, reinterpret_cast<char*>(&tokenSize), sizeof(tokenSize), sizeRead, flags);
      if (n <= 0) {
        if (n == 0 && sizeRead != 0) {
          throw std::runtime_error("Truncated net REPL record header");
        }
        return n;
      }
      if (token.empty()) {
        const size_t count = ntohl(tokenSize);
        if (count == 0 || count > maxNetREPLRecordTokenBytes) {
          throw std::runtime_error("Invalid incoming net REPL record size");
        }
        token.resize(count);
      }
      n = fill(fd, &token[0], token.size(), tokenRead, flags);
      if (n == 0) {
        throw std::runtime_error("Truncated net REPL record");
      }
      if (n < 0) {
        return n;
      }
      plaintext = protector->open(token.data(), token.size());
      if (plaintext.empty() || plaintext.size() > maxNetREPLRecordPlaintextBytes) {
        throw std::runtime_error("Invalid opened net REPL record size");
      }
      sizeRead = tokenRead = pos = 0;
      token.clear();
    }
    const size_t n = std::min(size, plaintext.size() - pos);
    std::memcpy(data, plaintext.data() + pos, n);
    pos += n;
    return static_cast<ssize_t>(n);
  }

  bool hasPlaintext() const { return pos < plaintext.size(); }

private:
  static ssize_t fill(int fd, char* buf, size_t size, size_t& have, int flags) {
    while (have < size) {
      const ssize_t n = recv(fd, buf + have, size - have, flags);
      if (n <= 0) {
        if (n < 0 && errno == EINTR) {
          continue;
        }
        return n;
      }
      have += static_cast<size_t>(n);
    }
    return 1;
  }

  std::unique_ptr<NetREPLRecordProtector> protector;
  uint32_t tokenSize = 0;
  size_t sizeRead = 0;
  std::string token;
  size_t tokenRead = 0;
  std::string plaintext;
  size_t pos = 0;
};

}}

#endif
