#include <hobbes/ipc/net.H> // connectSocket
#include <hobbes/net.H> // claimedLengthStep
#include <hobbes/util/os.H> // BUILD_LINUX, BUILD_OSX

#include <sys/socket.h>
#include <sys/stat.h>
#include <algorithm>
#include <cerrno>
#include <cstring>
#include <stdexcept>
#include <unistd.h>

#ifdef BUILD_LINUX
#include <sys/sendfile.h>
#endif

#include "netconnection.H"

int sendFlag() {
  #ifdef BUILD_LINUX
    return MSG_NOSIGNAL;
  #else // OSX does not support MSG_NOSIGNAL
    return 0;
  #endif
}

void initSocket(int fd) {
  #ifdef BUILD_OSX
    int set = 1;
    setsockopt(fd, SOL_SOCKET, SO_NOSIGPIPE, &set, sizeof(int));
  #else
    (void) fd;
  #endif
}


namespace hog {

DefaultNetConnection::DefaultNetConnection(const std::string& hostport) : fd(hobbes::connectSocket(hostport)) {
  if (this->fd < 0) {
    throw std::runtime_error("Failed to connect to: " + hostport);
  }
  initSocket(this->fd);
}

DefaultNetConnection::DefaultNetConnection(int fd) : fd(fd) {
  initSocket(this->fd);
}

DefaultNetConnection::~DefaultNetConnection() {
  close(this->fd);
}

bool DefaultNetConnection::send(const void* buf, size_t size) {
  const char* buffer = static_cast<const char*>(buf);
  size_t offset = 0;
  while (size > 0) {
    const ssize_t sent = ::send(this->fd, buffer + offset, size, sendFlag());
    if (sent < 0) {
      if (errno != EINTR) {
        return false;
      }
    } else {
      offset += sent;
      size -= sent;
    }
  }

  return true;
}

bool DefaultNetConnection::sendFile(int fd) {
  struct stat sb;
  if (fstat(fd, &sb) < 0) {
    return false;
  }

  // let the remote side know how big this file is
  const uint64_t fsize = sb.st_size;
  if (!this->send(&fsize, sizeof(fsize))) {
    return false;
  }

  // send that many bytes from the start of the file (wherever its descriptor
  // is positioned). Every pass moves 'offset' on, tries again, or fails.
  off_t offset = 0;
  while (offset < sb.st_size) {
    const size_t left = static_cast<size_t>(sb.st_size - offset);
#ifdef BUILD_LINUX
    const ssize_t n = sendfile(this->fd, fd, &offset, left);
#else
    // there is no sendfile with this signature, so copy
    char buf[65536];
    const ssize_t n = pread(fd, buf, std::min(left, sizeof(buf)), offset);
    if (n > 0) {
      if (!this->send(buf, static_cast<size_t>(n))) {
        return false;
      }
      offset += n;
    }
#endif
    if (n == 0) {
      // the file was cut short after its size was sent. The receiver waits for
      // bytes that don't exist, so this connection can't be used any more.
      errno = EIO; // (callers report errno, which the end of a file doesn't set)
      return false;
    }
    if (n < 0 && errno != EINTR && errno != EAGAIN) {
      return false;
    }
  }

  return true;
}

bool DefaultNetConnection::receive(void* buf, size_t size) {
  char* buffer = static_cast<char*>(buf);
  size_t offset = 0;
  while (size > 0) {
    const ssize_t received = recv(this->fd, buffer + offset, size, 0);
    if (received > 0) {
      offset += received;
      size -= received;
    }
    // a peer that disconnects mid-message reads 0 forever; counting that as
    // progress spun this loop on a dead connection, holding its descriptor
    // and a core
    else if (received == 0) {
      return false;
    }
    else if (errno != EINTR) {
      return false;
    }
  }

  return true;
}

std::string DefaultNetConnection::remoteHost() {
  return hobbes::remoteHostname(this->fd);
}

int DefaultNetConnection::remotePort() {
  return hobbes::remotePort(this->fd);
}

// a receive that ends at a clean end-of-stream leaves errno untouched, where
// strerror would otherwise report whatever it last held ("Undefined error: 0")
static std::string receiveError() {
  return errno == 0 ? std::string("connection closed") : std::string(strerror(errno));
}

void sendString(NetConnection& c, const std::string& str) {
  uint64_t size = str.size();
  const bool ok = c.send(&size, sizeof(size)) && c.send(str.data(), size);
  if (!ok) { throw std::runtime_error("sendString failed: " + receiveError()); }
}

// read a frame (a 64-bit length and then that many bytes) into 'dst'
//
// The length arrives before any of the data behind it, so a peer can claim a
// size that it will never send. A claim past the limit is refused outright, and
// one within it is trusted no further than the data that follows: 'dst' grows a
// piece at a time as that data arrives, so what a connection holds is in
// proportion to what was sent on it. (That is proved of a model of this loop,
// frameSizes in lean/HobbesCore/NetFrame.lean, which is checked against it.)
template <typename C>
static void receiveFrame(NetConnection& c, C* dst, uint64_t maxFrameBytes) {
  uint64_t size = 0;
  if (!c.receive(&size, sizeof(size))) {
    throw std::runtime_error("failed to receive frame size: " + receiveError());
  }
  if (size > maxFrameBytes) {
    throw std::runtime_error("rejected a " + std::to_string(size) + " byte frame (max " + std::to_string(maxFrameBytes) + ")");
  }

  dst->clear();
  for (size_t k = 0; k < size; ) {
    const size_t j = hobbes::net::claimedLengthStep<uint8_t>(k, size);
    dst->resize(k + j);
    if (!c.receive(&(*dst)[k], j)) {
      throw std::runtime_error("failed to receive frame body: " + receiveError());
    }
    k += j;
  }
}

void receiveIntoBuffer(NetConnection& c, std::vector<uint8_t>* dst, uint64_t maxFrameBytes)
{
  receiveFrame(c, dst, maxFrameBytes);
}

std::vector<uint8_t> receiveBuffer(NetConnection& c, uint64_t maxFrameBytes)
{
  std::vector<uint8_t> buffer;
  receiveFrame(c, &buffer, maxFrameBytes);
  return buffer;
}

std::string receiveString(NetConnection& c, uint64_t maxFrameBytes)
{
  std::string str;
  receiveFrame(c, &str, maxFrameBytes);
  return str;
}

} // namespace hog
