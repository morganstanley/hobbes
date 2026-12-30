/*****************************************
 * an optional quick-and-dirty web server that works through events
 ****************************************/

#ifndef HOBBES_EVENTS_HTTPD_HPP_INCLUDED
#define HOBBES_EVENTS_HTTPD_HPP_INCLUDED

#include <cstddef>
#include <string>
#include <vector>
#include <map>

namespace hobbes {

struct HTTPRequest {
  using Headers = std::map<std::string, std::string>;
  using Data = std::vector<char>;

  std::string method;
  std::string document;
  // In a request read by the server each header name appears once, under the
  // spelling it was first sent with, and its value has no leading or trailing
  // whitespace. A name sent more than once, in any mix of case, has its
  // values joined in order by ", " (RFC 9110 section 5.3), so the
  // authenticator and the handler always see the same single value.
  Headers     headers;
  Data        data;
};

// HTTP field names are case-insensitive. Compare a request header value with
// an expected secret without returning early on the first differing byte.
// The running time is bounded by the server-owned expected value rather than
// by a matching prefix supplied by the client.
//
// The comparison is of every byte, whitespace included. A header that was
// sent more than once does not match (its value is the joined list above),
// nor does one that a hand-built request holds under two spellings. Since
// the server strips whitespace from the ends of a header value, a secret
// that begins or ends with whitespace (a trailing space or newline read from
// a file, say) matches no request off the wire: strip it when loading it.
bool httpHeaderMatches(const HTTPRequest&, const std::string& name,
                       const std::string& expectedValue);

// Called with a complete request and the connection to answer it on, which
// the server closes when the handler returns.
//
// It runs on the event loop that serves every listener in the process, so
// nothing else is served until it returns. The connection is non-blocking. A
// handler that makes it blocking to write its reply (hi -w does) is kept from
// waiting indefinitely on a client that does not read by a send timeout of 10
// seconds, set on every connection when it is accepted: a send that the
// client takes nothing of for that long fails with EAGAIN (or returns a short
// count). Take that as the end of the reply. Sending again waits again, and
// a loop that retries on EAGAIN never ends while the client stays connected.
// The timeout is per send, so a client that reads slowly is not bounded by it.
using HTTPRequestHandler = void (*)(const HTTPRequest &, int, void *);

// Decides whether a request may reach the handler. Return true to let it.
// On false the server answers 401 Unauthorized, closes the connection and
// never calls the handler.
//
// It is called once per request, when the headers are complete and before
// any of the body is read: 'method', 'document' and 'headers' are set and
// 'data' is empty. A client that is turned away has therefore made the
// server hold at most the request line and headers (about 72KB), not the
// body it declares (up to maxHTTPRequestBodyBytes, below). An authenticator cannot inspect the body;
// a scheme that signs the body has to be checked by the handler.
//
// It runs on the event loop that serves every listener in the process, so it
// must not block: decide from the request and local state (a shared secret,
// a key, a table of tokens).
using HTTPRequestAuthenticator = bool (*)(const HTTPRequest &, void *);

// An HTTPRequestAuthenticator for a fronting proxy that authenticates users
// and forwards a shared secret in a request header. Pass a pointer to one of
// these, which must outlive the listener, as the authenticator's user data.
// The proxy must set the header itself, replacing whatever the client sent:
// see httpHeaderMatches for what does and does not match.
struct HTTPSharedSecret {
  std::string header; // e.g. "X-Hobbes-Proxy-Secret"
  std::string secret; // must not be empty, nor begin or end with whitespace
};
bool httpSharedSecretAuthenticator(const HTTPRequest &, void * /*HTTPSharedSecret* */);

// The largest body, in bytes, that a request may declare (its Content-Length).
// A request that declares more is refused when its headers are complete, before
// any of its body is read, and never reaches the handler.
//
// It is one limit for every listener in the process, and can be set at any time,
// from any thread. A request is held to the value there is when its headers are
// complete: one accepted then has its body read whole, whatever is set later.
//   - the default is 64 MiB;
//   - 0 admits only requests with no body (a Content-Length of 0, or none);
//   - SIZE_MAX in effect disables the limit.
// The body is held in memory, and the number of connections isn't limited.
size_t maxHTTPRequestBodyBytes();
void setMaxHTTPRequestBodyBytes(size_t);

// Without an authenticator a listener only ever binds IPv4 loopback
// (127.0.0.0/8). The port-only overload listens on 127.0.0.1. The host
// overload listens on the first loopback address the host has and throws
// std::runtime_error, before listening, if it has none: "" (every
// interface), "0.0.0.0", a routable address or a name with no loopback
// address is refused, not silently served unauthenticated.
//
// Loopback is not an authentication boundary. Every account on the host,
// anything on the host that relays connections, and a web page open in a
// browser on the host can send requests to a loopback listener; the server
// checks neither Host nor Origin. See "Networking and RPC assume a
// trusted network" in doc/en/security.rst, and use the authenticated overload (it accepts a
// loopback host too) when any of those is not trusted.
int installHTTPD(int port, HTTPRequestHandler, void* ud = nullptr);
int installHTTPD(const std::string& host, int port, HTTPRequestHandler,
                 void* ud = nullptr);

// To listen on another interface, supply an authenticator; it is checked
// before every request is dispatched, whatever the handler does. The server
// provides no TLS, so the connection is authenticated but not encrypted:
// terminate TLS in the fronting proxy and keep the proxy-to-Hobbes hop on a
// network segment you trust.
int installHTTPD(const std::string& host, int port, HTTPRequestHandler,
                 void* ud, HTTPRequestAuthenticator, void* authud);

}

#endif

