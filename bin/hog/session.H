/*
 * session : shorthand for running sessions to accumulate structured data
 */

#ifndef HOG_SESSION_H_INCLUDED
#define HOG_SESSION_H_INCLUDED

#include <hobbes/hobbes.H>
#include <hobbes/storage.H>
#include <hobbes/db/series.H>
#include <hobbes/util/str.H>

#include <stdexcept>

namespace hog {

// Is 'n' usable as a log statement name?
//
// A statement name arriving from an untrusted source (a batchrecv network
// client) is used three ways that all treat it as code rather than data: it is
// bound as a hobbes symbol (StoredSeries::bindAs), spliced into hobbes source
// text that is then compiled, and used as a variant constructor name. A name
// carrying hobbes syntax therefore rewrites the expression the daemon
// compiles, so names are restricted to what the producers actually emit --
// HSTORE(group, name, ...) names a C++ token -- rather than to whatever
// parses.
inline bool isValidStatementName(const std::string& n) {
  return hobbes::str::isIdentifier(n);
}

// The names that hog gives to what it stores in a log file besides the series of
// each statement, which are stored in the same file under the statements' names:
// the index of what was logged (one of the first two, by commit method) and the
// descriptions of the statements.
constexpr const char* autoCommitIndexName   = "log";
constexpr const char* manualCommitIndexName = "transactions";
constexpr const char* statementTableName    = "statements";

// Throws if a statement can't have this name: it isn't an identifier, or it is
// one of the names above, whatever the commit method.
void checkStatementName(const std::string&);

// Throws if a statement can't be allowed to have this type, as it was decoded
// from a producer's description of it.
//
// A type is rejected at the same two points a bad name is if it
//  * carries an expression (hobbes::embedsExpression), or
//  * isn't plain data (hobbes::whyNotPlainData): the readers in boot/read.hob and
//    whoever reads the log rely on that.
// Types with type variables are among those, and are refused here rather than
// when storage is set up: an init message can declare any number of statements,
// and a type with type variables may take up to hobbes::maxTypeVarSetBytes for
// the sets of their names. (What is left of that is a named type function whose
// body nests its own argument names, which is held to the same budget for each
// statement.)
void checkStatementType(const std::string& name, const hobbes::MonoTypePtr&);

// Throws if a producer on the network can't be allowed to have this type, which
// checkStatementType has accepted, because a few bytes could make a lot of work
// or take a lot of memory. It is if it has
//  * a part that isn't the type of any value,
//  * an array of elements that have no data, whose length nothing limits, or
//  * values that can take far more memory than they have data (maxMemoryFor).
// (Producers on this host aren't held to this, nor to a limit on the memory
// that their values are read into: see DecodeLimit in hstore_bridge.H.)
void checkWireType(const std::string& name, const hobbes::MonoTypePtr&);

// make a storage file (via appendStorageSession) and produce a function to write transactions into it
// support optionally merging log session data where type structures are identical
// provide a hook to users who want to see what output file gets decided and why
class SessionGroup;
SessionGroup* makeSessionGroup(bool consolidate = false, hobbes::StoredSeries::StorageMode sm = hobbes::StoredSeries::Raw);
void destroySessionGroup(SessionGroup*);

// In a non-consolidated group, the returned function owns its storage session;
// releasing the function closes the writer and its mappings. Consolidated
// groups retain and reuse their matching sessions.
using ProcessTxnF = std::function<void (hobbes::storage::Transaction &)>;
ProcessTxnF appendStorageSession(SessionGroup*, const std::string& dirPfx, hobbes::storage::PipeQOS qos, hobbes::storage::CommitMethod cm, const hobbes::storage::statements& stmts);

// Does the group have a session that stores exactly these statements (the same
// names, IDs and type descriptions, in this order), in any directory? If so
// their types have been through the checks above.
bool hasSessionReadyFor(SessionGroup*, const hobbes::storage::statements& stmts);

// Does the group store what it's sent compressed?
bool storesCompressed(const SessionGroup*);

// support merging log session data where type structures are identical
// (what the functions above ask of a group: makeSessionGroup gives one of the
// two in session.C)
class SessionGroup {
public:
  virtual ~SessionGroup() = default;
  virtual ProcessTxnF appendStorageSession(const std::string& dirPfx, hobbes::storage::PipeQOS qos, hobbes::storage::CommitMethod cm, const hobbes::storage::statements& stmts) = 0;
  virtual bool hasSessionReadyFor(const hobbes::storage::statements& stmts) = 0;
  virtual hobbes::StoredSeries::StorageMode storageMode() const = 0;
};

// common way to prepare output directories from dir prefix patterns
std::string ensureDirExists(const std::string& dirPfx);

class ShutdownException : public std::runtime_error {
public:
  explicit ShutdownException(const std::string& msg) : std::runtime_error(msg) {}
};

}

#endif

