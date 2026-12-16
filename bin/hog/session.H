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

// A statement's type description is decoded with the general type decoder,
// which accepts TExpr -- a whole serialized expression tree carried inside a
// type. Nothing a log producer legitimately stores needs one, and accepting it
// hands the compiler an expression that came off the wire, so a type for
// which hobbes::embedsExpression (lang/type.H) holds is rejected at the same
// two points a bad name is.
//
// So is one for which hobbes::whyNotPlainData has an answer. The decoder takes
// member names verbatim, and a field or constructor named as if head/tail
// deconstruction had hidden it is counted by the memory layout but skipped by
// the FixedWidth instances in boot/read.hob, so a reader would check for fewer
// bytes than it goes on to load from the transaction. And a file reference is
// stored as a number here but loaded as a value of the type it refers to by
// whoever reads the log, whatever that type is. A type with type variables
// has no values to store either, and neither has a type function, or an
// application of anything but a named type function to its arguments. They are
// refused here rather than when storage is set up: an init message can declare
// any number of statements, and a type with type variables may take up to
// hobbes::maxTypeVarSetBytes for the sets of their names. (What is left of that
// is a named type function whose body nests its own argument names, which is
// held to the same budget for each statement.)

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

// common way to prepare output directories from dir prefix patterns
std::string ensureDirExists(const std::string& dirPfx);

class ShutdownException : public std::runtime_error {
public:
  explicit ShutdownException(const std::string& msg) : std::runtime_error(msg) {}
};

}

#endif

