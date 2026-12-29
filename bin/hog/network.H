#ifndef HOG_NETWORK_H_INCLUDED
#define HOG_NETWORK_H_INCLUDED

#include "netconnection.H"
#include "netserver.H"

#include <functional>
#include <memory>
#include <string>
#include <vector>

namespace hog {

// Transport factories. hog reaches the network only through these, so a consumer
// can install its own NetServer/NetConnection implementations -- e.g. to add
// authentication and/or encryption (Kerberos/GSSAPI, TLS, ...) -- without hog
// itself depending on any such library. See doc/en/hog-custom-transport.md.
//
// Install factories BEFORE starting the receive server or any senders. Installation
// is not synchronized against concurrent create* calls, so do it during startup.
// Passing an empty std::function restores the built-in plaintext transport.
using NetServerFactory     = std::function<std::unique_ptr<NetServer>(const std::string& hostport)>;
using NetConnectionFactory = std::function<std::unique_ptr<NetConnection>(const std::string& hostport)>;

void setNetServerFactory(NetServerFactory);
void setNetConnectionFactory(NetConnectionFactory);

// Receive side: the listener/acceptor (batchrecv). Overridable via setNetServerFactory.
std::unique_ptr<NetServer> createNetServer(const std::string& hostport);

// Send side: an outbound connection (batchsend). Overridable via setNetConnectionFactory.
std::unique_ptr<NetConnection> createNetConnection(const std::string& hostport);

// Wrap an already-accepted socket fd. Used by DefaultNetServer::accept(); a custom
// NetServer performs its own accept/handshake and need not call this.
std::unique_ptr<NetConnection> createNetConnection(int fd);

// Named transports, for hog's --auth <mode> argument.
//
// The hog program does not use the network until it has been told, with
// --auth, how its peers are authenticated. "none" is the built-in plaintext
// transport, which authenticates nobody; a process that requires
// authentication (hobbes::netREPLRequiresAuthentication(), as a build with
// HOBBES_REQUIRE_NETREPL_AUTH does from the start) refuses it. A program adds
// its own modes ("kerberos", say) with registerNetTransport before it parses
// its arguments, each a pair of the factories above.
//
// registerNetTransport throws for an empty name, for "none" and for an empty
// factory; a name registered twice keeps the later pair.
void registerNetTransport(const std::string& name, NetServerFactory, NetConnectionFactory);

// the modes --auth takes in this process, "none" among them unless it is refused
std::vector<std::string> netTransports();

// Installs the factories of the named transport, as setNetServerFactory and
// setNetConnectionFactory would. Throws std::runtime_error, naming the modes
// there are, for an empty name (--auth was not given), a name that is not
// registered, and "none" where authentication is required.
void selectNetTransport(const std::string& name);

} // namespace hog

#endif // HOG_NETWORK_H_INCLUDED
