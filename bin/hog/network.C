#include "network.H"

#include <hobbes/ipc/net.H>

#include <map>
#include <stdexcept>
#include <utility>

namespace hog {

namespace {

// The built-in transport authenticates nobody: whoever can reach a receiver
// can send it sessions, and a sender takes whoever answers for its receiver.
// A process that requires authentication (hobbes::netREPLRequiresAuthentication,
// from a build with HOBBES_REQUIRE_NETREPL_AUTH or at the program's request)
// gets neither end of it.
void refuseBuiltInTransportWhereAuthIsRequired(const char* what, const char* install) {
  if (hobbes::netREPLRequiresAuthentication()) {
    throw std::runtime_error(std::string("hog: this process requires an authenticated transport (HOBBES_REQUIRE_NETREPL_AUTH) and the built-in one, which is not, was asked to ") + what + "; install one with " + install);
  }
}

std::unique_ptr<NetServer> defaultNetServer(const std::string& hostport) {
  refuseBuiltInTransportWhereAuthIsRequired("listen", "hog::setNetServerFactory");
  return std::unique_ptr<NetServer>(new DefaultNetServer(hostport));
}

std::unique_ptr<NetConnection> defaultNetConnection(const std::string& hostport) {
  refuseBuiltInTransportWhereAuthIsRequired("connect", "hog::setNetConnectionFactory");
  return std::unique_ptr<NetConnection>(new DefaultNetConnection(hostport));
}

NetServerFactory& serverFactory() {
  static NetServerFactory f = defaultNetServer;
  return f;
}

NetConnectionFactory& connectionFactory() {
  static NetConnectionFactory f = defaultNetConnection;
  return f;
}

struct NamedTransport {
  NetServerFactory     server;
  NetConnectionFactory connection;
};

std::map<std::string, NamedTransport>& namedTransports() {
  static std::map<std::string, NamedTransport> ts;
  return ts;
}

const char* const builtInTransportName = "none";

std::string transportChoices() {
  std::string r;
  for (const auto& n : netTransports()) {
    if (!r.empty()) r += ", ";
    r += n;
  }
  return r.empty() ? "no mode is registered in this program" : "one of: " + r;
}

} // namespace

void registerNetTransport(const std::string& name, NetServerFactory server, NetConnectionFactory connection) {
  if (name.empty() || name == builtInTransportName) {
    throw std::runtime_error("hog: a transport cannot be registered as '" + name + "'");
  }
  if (!server || !connection) {
    throw std::runtime_error("hog: the transport '" + name + "' needs a server factory and a connection factory");
  }
  namedTransports()[name] = NamedTransport{std::move(server), std::move(connection)};
}

std::vector<std::string> netTransports() {
  std::vector<std::string> r;
  if (!hobbes::netREPLRequiresAuthentication()) {
    r.emplace_back(builtInTransportName);
  }
  for (const auto& t : namedTransports()) {
    r.push_back(t.first);
  }
  return r;
}

void selectNetTransport(const std::string& name) {
  if (name.empty()) {
    throw std::runtime_error("hog: sending or receiving over the network needs --auth <mode> (" + transportChoices() + ")");
  }
  if (name == builtInTransportName) {
    if (hobbes::netREPLRequiresAuthentication()) {
      throw std::runtime_error("hog: --auth none is refused, because this process requires an authenticated transport (HOBBES_REQUIRE_NETREPL_AUTH); the modes: " + transportChoices());
    }
    setNetServerFactory(NetServerFactory());
    setNetConnectionFactory(NetConnectionFactory());
    return;
  }
  const auto t = namedTransports().find(name);
  if (t == namedTransports().end()) {
    throw std::runtime_error("hog: --auth " + name + " is not a transport of this program (" + transportChoices() + ")");
  }
  setNetServerFactory(t->second.server);
  setNetConnectionFactory(t->second.connection);
}

void setNetServerFactory(NetServerFactory f) {
  serverFactory() = f ? std::move(f) : NetServerFactory(defaultNetServer);
}

void setNetConnectionFactory(NetConnectionFactory f) {
  connectionFactory() = f ? std::move(f) : NetConnectionFactory(defaultNetConnection);
}

std::unique_ptr<NetServer> createNetServer(const std::string& hostport)
{
  return serverFactory()(hostport);
}

std::unique_ptr<NetConnection> createNetConnection(const std::string& hostport)
{
  return connectionFactory()(hostport);
}

std::unique_ptr<NetConnection> createNetConnection(int fd)
{
  return std::unique_ptr<NetConnection>(new DefaultNetConnection(fd));
}

} // namespace hog
