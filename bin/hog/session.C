#include <algorithm>
#include <atomic>
#include <condition_variable>
#include <iostream>
#include <map>
#include <memory>
#include <mutex>
#include <set>
#include <thread>
#include <glob.h>

#include <hobbes/db/storeerrors.H>
#include <hobbes/eval/hlock.H>
#include <hobbes/util/codec.H>
#include <hobbes/util/perf.H>
#include <hobbes/util/str.H>
#include <hobbes/fregion.H>

#include "session.H"
#include "hstore_bridge.H"
#include "limits.H"
#include "boot/gen/boot.H"

#define out std::cout << "[" << hobbes::showDateTime(hobbes::time() / 1000) << "]: "

using namespace hobbes;

namespace hog {

cc* loggerCompiler() {
  static cc* c = nullptr;
  if (c == nullptr) {
    c = new cc();
    c->bind("hstoreCanRead",              &hstoreCanRead);
    c->bind("hstoreCanMake",              &hstoreCanMake);
    c->bind("hstoreUnsafeRead",           &hstoreUnsafeRead);
    c->bind("hstoreUnsafeReadFixedArray", &hstoreUnsafeReadFixedArray);
    compileBootCode(*c);
  }
  return c;
}

DEFINE_STRUCT(
  Stmt,
  (strref, name),
  (size_t, flags),
  (strref, display),
  (strref, file),
  (size_t, line)
);

// create every directory in a path if it doesn't exist already
//  (equivalent to 'mkdir -p')
std::string ensureDirExists(const std::string& dirPfx) {
  hobbes::str::seq ps = hobbes::str::csplit(dirPfx, "/");
  std::ostringstream pfx;
  if (!ps.empty()) {
    for (size_t i = 0; i < (ps.size()-1); ++i) {
      pfx << ps[i] << "/";
      if (mkdir(pfx.str().c_str(), S_IRWXU | S_IRWXG | S_IRWXO) == -1 && errno != EEXIST) {
        throw std::runtime_error("Failed to make directory '" + pfx.str() + "' with error: " + strerror(errno));
      }
    }
  } else {
    pfx << ".";
  }
  return pfx.str();
}

std::string freshTempFile(const std::string& dirPfx) {
  auto p = str::rsplit(dirPfx, "/");
  if (p.first.empty()) {
    return uniqueFilename("./.tmp.", ".db");
  } else {
    return uniqueFilename(p.first + "/.tmp.", ".db");
  }
}

struct Session {
  Session() : db(nullptr), ownsDB(false) {}

  ~Session() {
    for (auto* stream : this->streams) {
      delete stream;
    }
    if (this->ownsDB) {
      delete this->db;
    }
  }

  // the file being written into
  hobbes::writer* db;
  // FileAllocMethod owns db until ready() succeeds. After that, the session
  // owns it and must close it when the connection/session is released.
  bool ownsDB;

  // sections of the file for structured data
  using StoredSeriess = std::vector<hobbes::StoredSeries *>;
  StoredSeriess streams;

  // functions for actually writing stream data
  // (false if there was no value to read: what is left of the transaction then can't be told apart)
  using WriteFn = bool (*)(hobbes::storage::Transaction *);
  using WriteFns = std::vector<WriteFn>;

  WriteFns writeFns;

  // scratch space to accumulate transaction descriptions
  // (just used for manual-commit sessions)
  std::vector<size_t> txnScratch;

  // has it been said that part of a transaction was ignored? (once for each
  // reason: a producer chooses how often these happen)
  bool saidUnknownID = false;
  bool saidUnreadValue = false;
};

// A log file must have exactly one writer: a series keeps its write position
// to itself and only the stored record count in the file, so a second writer
// on the same file never sees a batch fill up and runs off the end of it
// (and then off the end of the file's mapping). Nothing in the file says
// that it is being written, so a session holds its file with lockForWriting
// (db/file.H) for as long as it has it open, and a file that cannot be taken
// is never appended to -- whether the writer that has it is another session
// of this process or another hog on the same directory.

// nobody else can have a fresh file, so locking it just marks it as being written
// (if that fails, the file system doesn't support the lock and nothing stops a second writer -- say so)
static void markFreshFileAsWritten(writer* f, const std::string& path) {
  if (!lockForWriting(f)) {
    out << "warning: unable to lock '" << path << "' for writing, log files here are not protected against a second writer" << std::endl;
  }
}

// How many values a batch of a series has room for.
//
// A series takes the space for a whole batch when it is made, and again each
// time one fills up. How large a value is, is for the producer to say, so a
// batch of a statement's series is bounded in bytes as well: a session that
// declared a statement with large values and logged nothing had 10000 of them
// allocated, up to 2GB for each statement.
static const size_t seriesBatchLength = 10000;
static const size_t seriesBatchBytes  = 1024 * 1024;

static size_t statementBatchLength(cc* c, const std::string& name, const MonoTypePtr& pty, hobbes::StoredSeries::StorageMode sm) {
  if (sm != hobbes::StoredSeries::Raw) {
    // (compressed storage doesn't make room by the size of a value)
    return seriesBatchLength;
  }
  const size_t sz = storageSizeOf(storeAs(c, pty));
  if (sz > seriesBatchBytes) {
    throw std::runtime_error("rejected log session: a value of statement '" + name + "' is stored in " + str::from(sz) + " bytes, and can have " + str::from(seriesBatchBytes) + " at most");
  }
  return sz == 0 ? seriesBatchLength : std::min(seriesBatchLength, seriesBatchBytes / sz);
}

// ... and in a file that may have the series already: the length that a batch
// has is part of a series' type, and the files of a hog that didn't bound
// batches in bytes have series of 10000 that a session can still go on with
static size_t statementBatchLength(writer* f, cc* c, const std::string& name, const MonoTypePtr& pty, hobbes::StoredSeries::StorageMode sm) {
  const size_t n = statementBatchLength(c, name, pty, sm);
  if (sm == hobbes::StoredSeries::Raw && n != seriesBatchLength) {
    const auto b = f->fileData()->bindings.find(name);
    if (b != f->fileData()->bindings.end()) {
      try {
        if (fregion::inferBatchSize(b->second.type) == seriesBatchLength) {
          return seriesBatchLength;
        }
      } catch (std::exception&) {
        // (it isn't a series: opening it will say so)
      }
    }
  }
  return n;
}

// the series that says which statements were logged, and in what order
//   auto-commit   -- 'log', with an entry for each statement logged
//   manual-commit -- 'transactions', with a record for each transaction and the entries logged in it
static std::string indexSeriesName(storage::CommitMethod cm) {
  return cm == storage::AutoCommit ? autoCommitIndexName : manualCommitIndexName;
}
static MonoTypePtr indexSeriesType(cc* c, storage::CommitMethod cm, const Variant::Members& txnEntries) {
  if (cm == storage::AutoCommit) {
    return Variant::make(txnEntries);
  } else {
    Record::Members txnRecord;
    txnRecord.push_back(Record::Member("time",    lift<datetimeT>::type(*c)));
    txnRecord.push_back(Record::Member("entries", arrayty(Variant::make(txnEntries))));
    return Record::make(txnRecord);
  }
}

// a basic transactional file allocation method -- just start a fresh file
class AllocFreshFile {
public:
  AllocFreshFile(const std::string& dirPfx, storage::CommitMethod, const storage::statements&, hobbes::StoredSeries::StorageMode) : dirPfx(dirPfx) {
    this->tmpPath = freshTempFile(dirPfx);
    this->f       = new writer(this->tmpPath);
    markFreshFileAsWritten(this->f, this->tmpPath);
  }
  ~AllocFreshFile() {
    if (!this->tmpPath.empty()) {
      unlink(this->tmpPath.c_str());
    }
    delete this->f;
  }

  std::string ready() {
    std::string fpath = moveToUniqueFilename(this->tmpPath, this->dirPfx, ".log");
    this->tmpPath = "";
    this->f = nullptr;
    return fpath;
  }

  writer* file() { return this->f; }
private:
  std::string dirPfx;
  std::string tmpPath;
  writer*     f;
};

// a transactional file allocation method to either find the first file to append into (if a matching file exists) or else start a fresh file
class AppendFirstMatchingFile {
public:
  AppendFirstMatchingFile(const std::string& dirPfx, storage::CommitMethod cm, const storage::statements& stmts, hobbes::StoredSeries::StorageMode sm) : dirPfx(dirPfx) {
    // files are matched by the 'log' / 'transactions' definition that only raw storage makes,
    // so a match is a raw file -- one whose series compressed storage can't resume. Compressed
    // sessions always start a fresh file.
    this->f = (sm == hobbes::StoredSeries::Raw) ? findMatchingFile(dirPfx, cm, stmts) : nullptr;

    if (this->f == nullptr) {
      this->tmpPath = freshTempFile(dirPfx);
      this->f       = new writer(this->tmpPath);
      markFreshFileAsWritten(this->f, this->tmpPath);
    }
  }
  ~AppendFirstMatchingFile() {
    if (!this->tmpPath.empty()) {
      unlink(this->tmpPath.c_str());
    }
    delete this->f;
  }

  std::string ready() {
    std::string fpath;
    if (this->tmpPath.empty()) {
      // we successfully found a file to append into
      fpath = this->f->file();
    } else {
      // we had to allocate a new file
      fpath = moveToUniqueFilename(this->tmpPath, this->dirPfx, ".log");
      this->tmpPath = "";
    }
    this->f = nullptr;
    return fpath;
  }

  writer* file() { return this->f; }
private:
  std::string dirPfx;
  std::string tmpPath;
  writer*     f;

  // The files that a session can go on with are the ones that hog made for its
  // path: '<path>-<number>.log' (see moveToUniqueFilename). The path has the
  // name of the group in it, which is a producer's to choose, so
  //  * a file is taken by its whole name, not by how it starts: where groups
  //    share a directory ('-d logs/$GROUP'), the files of 'orders_x' start
  //    as those of 'orders' do
  //  * the path is searched for as it is written: '*', '?', '[' and a
  //    backslash in it stand for themselves
  static writer* findMatchingFile(const std::string& dirPfx, storage::CommitMethod cm, const storage::statements& stmts) {
    std::string pattern;
    for (char ch : dirPfx) {
      if (ch == '*' || ch == '?' || ch == '[' || ch == ']' || ch == '\\') {
        pattern += '\\';
      }
      pattern += ch;
    }
    pattern += "-*.log";

    glob_t g;
    if (glob(pattern.c_str(), GLOB_NOSORT, nullptr, &g) == 0) {
      for (size_t i = 0; i < g.gl_pathc; ++i) {
        if (!isUniqueFilename(g.gl_pathv[i], dirPfx, ".log")) {
          continue;
        }
        writer* f = nullptr;
        try {
          // only append to a file that has no other writer (see lockForWriting)
          // (taken as the file is opened, which throws if another writer has it, because opening a writer
          //  on an empty file initializes it and what is matched can't be changed by a writer that has it;
          //  then asked for again, because a file that can't be locked at all still opens, and is left alone)
          f = new writer(g.gl_pathv[i], WriterAccess::exclusive);
          if (lockForWriting(f) && fileMatchesStatements(f, cm, stmts)) {
            // (this throws, and so goes on to the next file, if the session can't be opened in this one)
            requireSessionSeries(f, cm, stmts);
            globfree(&g);
            return f;
          } else {
            delete f;
          }
        } catch (...) {
          delete f;
        }
      }
      globfree(&g);
    }

    return nullptr; // couldn't find any matching file
  }

  // The statements are matched with a file's log type less its file references,
  // to undo what storage adds to the type of each statement. That takes away
  // the ones that a statement's own type has too, and whatever has the name of
  // the log is taken to be it (a statement can have that name). So a file can
  // match and still have a series at another type than this session's.
  //
  // A session opens each of its series by its name and exact type, and ends if
  // one is there at another type. A file like that would end every session with
  // these statements for as long as it's there, so it isn't one to go on with:
  // each series that the session opens has to be in the file, as it will be opened.
  static void requireSessionSeries(writer* f, storage::CommitMethod cm, const storage::statements& stmts) {
    cc* c = loggerCompiler();

    Variant::Members txnEntries;
    for (const auto& stmt : stmts) {
      const MonoTypePtr pty = decode(stmt.type);
      f->unsafeLookupOffset(stmt.name, StoredSeries::seriesTypeDesc(StoredSeries::Raw, c, pty, statementBatchLength(f, c, stmt.name, pty, StoredSeries::Raw)));
      txnEntries.push_back(Variant::Member(stmt.name, fileRefTy(storeAs(c, pty)), stmt.id));
    }
    f->unsafeLookupOffset(indexSeriesName(cm), StoredSeries::seriesTypeDesc(StoredSeries::Raw, c, indexSeriesType(c, cm, txnEntries), seriesBatchLength));
  }

  static bool fileMatchesStatements(writer* f, storage::CommitMethod cm, const storage::statements& stmts) {
    // find the log space variant
    if (cm == storage::AutoCommit) {
      // must be written as a log sequence
      auto lgdefn = f->fileData()->bindings.find(autoCommitIndexName);

      if (lgdefn != f->fileData()->bindings.end()) {
	if (auto bty = fregion::maybeStoredBatchType(lgdefn->second.type)) {
          auto lgty = ty::elimFileRefs(bty);
          if (lgty->tid == PRIV_HPPF_TYCTOR_VARIANT) {
            return variantSpaceMatches(*reinterpret_cast<const ty::Variant*>(lgty.get()), stmts);
          }
        }
      }
    } else {
      // must be written as transactions
      auto txndefn = f->fileData()->bindings.find(manualCommitIndexName);

      if (txndefn != f->fileData()->bindings.end()) {
        // match txnty with | {time:_, entries:[t]} -> t
	if (auto bty = fregion::maybeStoredBatchType(txndefn->second.type)) {
          auto txnty = ty::elimFileRefs(bty);
          if (txnty->tid == PRIV_HPPF_TYCTOR_STRUCT) {
            const auto* txnr = reinterpret_cast<const ty::Struct*>(txnty.get());
            if (txnr->fields.size() == 2 && txnr->fields[0].at<0>() == "time" && txnr->fields[1].at<0>() == "entries") {
              if (txnr->fields[1].at<2>()->tid == PRIV_HPPF_TYCTOR_ARR) {
                const auto* txner = reinterpret_cast<const ty::Arr*>(txnr->fields[1].at<2>().get());
                if (txner->t->tid == PRIV_HPPF_TYCTOR_VARIANT) {
                  return variantSpaceMatches(*reinterpret_cast<const ty::Variant*>(txner->t.get()), stmts);
                }
              }
            }
          }
        }
      }
    }

    return false;
  }

  static bool variantSpaceMatches(const ty::Variant& vp, const storage::statements& stmts) {
    if (vp.ctors.size() != stmts.size()) {
      // the variant space must be exactly as large as the statement space
      return false;
    } else {
      // each variant constructor must match each statement by position, name, ID, and type
      for (size_t i = 0; i < stmts.size(); ++i) {
        if (vp.ctors[i].at<0>() != stmts[i].name || vp.ctors[i].at<1>() != stmts[i].id || vp.ctors[i].at<2>() != ty::decode(stmts[i].type)) {
          return false;
        }
      }
      return true;
    }
  }
};

// Works out how many bytes a value of a type has in a transaction at least, and
// on the way looks for
//  * an array whose elements have no data: '()', or what is made of nothing
//    else, as {a:()}, [:()|5:] and [:int|0:] are
//  * a value that can take far more memory than that (see maxMemoryFor)
//  * something that isn't the type of any value, as a type-level string, or a
//    named type that stands for itself
//
// Named types and applied type functions are looked at as what they stand for.
// What an application reduces to is a type that the description doesn't have in
// it, and it can hold further applications, so this counts its own depth and has
// the reductions that it makes share one budget (TypeReductionWork).
class WireBytes {
public:
  bool arrayOfNothing = false;
  bool tooLarge       = false;
  bool noValues       = false;

  void check(const MonoTypePtr& t) { made(t); }
private:
  TypeReductionWork               work;
  std::map<MonoTypePtr, uint64_t> seen; // (a type made by a reduction has to outlive its entry)
  size_t                          depth = 0;

  // (a sum or product past this is as good as any: no type is as large)
  static constexpr uint64_t most = uint64_t{1} << 40;
  static uint64_t add(uint64_t x, uint64_t y) { return std::min(x + y, most); }
  static uint64_t mul(uint64_t x, uint64_t y) { uint64_t r = 0; return __builtin_mul_overflow(x, y, &r) ? most : std::min(r, most); }

  // what a reader makes room for before it reads all of it: a statement's
  // value, an array's element, a record
  uint64_t made(const MonoTypePtr& t) {
    const uint64_t n = least(t);
    tooLargeFor(t, n);
    return n;
  }

  void tooLargeFor(const MonoTypePtr& t, uint64_t n) {
    // (only a type that has values has a size)
    this->tooLarge = this->tooLarge || (!this->noValues && sizeOf(t) > maxMemoryFor(n));
  }

  uint64_t element(const MonoTypePtr& t) {
    const uint64_t n = made(t);
    this->arrayOfNothing = this->arrayOfNothing || n == 0;
    return n;
  }

  uint64_t least(const MonoTypePtr& t) {
    const auto s = this->seen.find(t);
    if (s != this->seen.end()) {
      return s->second;
    }
    if (++this->depth > maxDecodeNesting) {
      throw std::runtime_error("rejected log session: a statement has a type nested too deeply");
    }

    const MonoTypePtr rt = repType(t);
    uint64_t r = 0;
    if (const auto* a = is<Array>(rt)) {
      element(a->type());
      r = sizeof(long); // (its length)
    } else if (const auto* fa = is<FixedArray>(rt)) {
      r = mul(element(fa->type()), static_cast<uint64_t>(fa->requireLength()));
      tooLargeFor(rt, r);
    } else if (const auto* rec = is<Record>(rt)) {
      for (const auto& m : rec->members()) {
        r = add(r, least(m.type));
      }
      tooLargeFor(rt, r);
    } else if (const auto* v = is<Variant>(rt)) {
      r = v->members().empty() ? 0 : most;
      for (const auto& m : v->members()) {
        r = std::min(r, least(m.type));
      }
      r = add(r, sizeof(int)); // (its tag)
    } else if (is<Prim>(rt) != nullptr) {
      r = sizeOf(rt);
    } else {
      this->noValues = true;
      r = most;
    }

    --this->depth;
    this->seen[t] = r;
    return r;
  }
};

void checkStatementType(const std::string& name, const MonoTypePtr& t) {
  const std::string rejected = "rejected log session: statement '" + name + "' has a type ";

  // The general decoder accepts a whole serialized expression tree inside a
  // type; nothing a producer legitimately stores needs one, and accepting it
  // hands the compiler an expression that came off the wire.
  if (embedsExpression(t)) {
    throw std::runtime_error(rejected + "carrying an embedded expression");
  }

  // It also takes whatever else a description says, and a statement's values
  // are read out of a transaction by its type and then stored in a file that
  // says they have that type, so the type has to describe plain data, which is
  // all a producer emits (storage.H):
  //  * a record field or a variant constructor can arrive with the ".p"
  //    prefix that head/tail deconstruction gives a member it has hidden.
  //    The memory layout counts such a member, but the readers compiled
  //    from boot/read.hob walk the type by head and tail and never see it:
  //    they check a transaction for the bytes of the members they found
  //    and then load the whole value, reading past the transaction by the
  //    size of whatever was hidden
  //  * a file reference 'T@?' is read and stored as the number it is,
  //    whatever T is, but whoever reads the log loads it as a T: a number
  //    the producer chose becomes a closure to call or an array to follow
  //  * functions, existential types, recursive types and opaque C++ types
  //    have no values that could arrive in a transaction
  const std::string notData = whyNotPlainData(t);
  if (!notData.empty()) {
    throw std::runtime_error(rejected + "with " + notData);
  }

}

void checkWireType(const std::string& name, const MonoTypePtr& t) {
  const std::string rejected = "rejected log session: statement '" + name + "' has a type ";

  // The readers hold the length of an array to the bytes that are left in the
  // transaction, and the length of a fixed-length array is held to its size.
  // Elements that have no data take no bytes, so neither says anything about
  // how many there are: the next array in the transaction can claim the same
  // bytes again, and [:()|n:] has size 0 for any n. But reading or storing the
  // array takes a step for each of them.
  WireBytes wire;
  wire.check(t);
  if (wire.noValues) {
    throw std::runtime_error(rejected + "with a part that isn't the type of a value");
  }
  if (wire.arrayOfNothing) {
    throw std::runtime_error(rejected + "with an array of elements that have no data");
  }

  // Memory for a value is allocated and cleared before all of it has been read,
  // and a variant is stored whole, so a few bytes could ask for a lot of either
  if (wire.tooLarge) {
    throw std::runtime_error(rejected + "with values that can take far more memory than they have data (a variant with one very large constructor does)");
  }
}

void checkStatementName(const std::string& name) {
  // (a name that isn't an identifier can have anything in it, so it isn't shown)
  if (!isValidStatementName(name)) {
    throw std::runtime_error("rejected log session: statement name is not an identifier");
  }
  if (name == autoCommitIndexName || name == manualCommitIndexName || name == statementTableName) {
    throw std::runtime_error("rejected log session: statement name '" + name + "' is reserved for what hog stores in a log file itself");
  }
}

// Validate every untrusted field of an init message up front, before any
// storage file is created, so a rejected session leaves nothing behind.
//
// IDs: a producer allocates statement IDs as a dense sequence from 0
// (allocateStorageStatement in storage.H), and every per-statement vector
// here is indexed by ID. The IDs in an init message are untrusted input -- a
// network producer is not authenticated -- so hold them to that invariant
// instead of sizing the vectors to whatever arrives:
//
//   * an ID near 2^32 wrapped 'id + 1' to zero, so the resize left the
//     vectors empty and the assignment that followed wrote far past them,
//   * an ID merely large reserved memory in proportion to it, and
//   * a sparse or repeated ID left null entries that a transaction could
//     then reach by ID, where only the vector's length was checked.
//
// Names and types: see the per-statement checks below.
static void checkStatements(const storage::statements& stmts) {
  std::vector<bool> seen(stmts.size(), false);
  std::set<std::string> names;

  for (const auto& stmt : stmts) {
    if (stmt.id >= stmts.size()) {
      throw std::runtime_error("rejected log session: statement '" + stmt.name + "' has ID #" + str::from(stmt.id) + " out of range for " + str::from(stmts.size()) + " statements");
    }
    if (seen[stmt.id]) {
      throw std::runtime_error("rejected log session: statement ID #" + str::from(stmt.id) + " appears more than once");
    }
    seen[stmt.id] = true;

    // The name is treated as code downstream -- bound as a symbol, spliced
    // into hobbes source that gets compiled, and used as a variant
    // constructor name -- so a name carrying hobbes syntax would rewrite the
    // expression this compiles. batchrecv refuses one at ingestion; check
    // here too, because local sessions reach initStorageSession by another
    // path. Checked in this pre-allocation pass rather than in the loop below
    // so a rejected session leaves no partial storage file behind.
    // The same goes for the names of what hog stores beside the statements.
    checkStatementName(stmt.name);

    // Each statement gets a series of its own, bound in the storage file
    // under the statement's name, so the names have to be distinct as well
    // as the IDs. A producer's are -- it keeps its statements in a map keyed
    // by name (allocateStorageStatement in storage.H) -- but a repeated name
    // off the wire resolved to the series already made for the first
    // statement, so two writers, possibly of different types, shared one
    // series' storage.
    if (!names.insert(stmt.name).second) {
      throw std::runtime_error("rejected log session: statement name '" + stmt.name + "' appears more than once");
    }

    checkStatementType(stmt.name, decode(stmt.type));
  }
}

// read and store one statement's value, and release the memory that took (a
// transaction can have any number of statements)
//
// Where there is no value to be read, what follows isn't the next statement: its
// place can't be told, so the caller ignores the rest of the transaction.
//
// (the compiled function that does it can't have an exception pass through it,
//  so an error is kept until it has returned: see StoreErrors)
//
// That is said once for a session, and so is an unknown statement: how many
// transactions end this way is up to the producer, and a line for each would
// let it have hog write far more than it was sent.
static bool storeStatement(Session* s, storage::Transaction* txn, uint32_t id) {
  StoreErrors errors;
  const bool stored = s->writeFns[id](txn);
  resetMemoryPool();
  errors.rethrow();
  if (!stored && !s->saidUnreadValue) {
    s->saidUnreadValue = true;
    out << "couldn't read a value for log id #" << id << " (it's incomplete, or would take too much memory), ignoring the rest of its transaction (and any later one like it, without saying so again)" << std::endl;
  }
  return stored;
}

// is this a statement of the session's?
//
// A statement has no length of its own in a transaction, so after an id that
// the session doesn't have there is no telling where the next one starts: the
// caller ignores the rest of the transaction, as for a value that can't be read.
static bool knownStatement(Session* s, uint32_t id) {
  if (id < s->writeFns.size()) {
    return true;
  }
  if (!s->saidUnknownID) {
    s->saidUnknownID = true;
    out << "got bad log id #" << id << " (the session has " << s->writeFns.size() << " statements), ignoring the rest of its transaction (and any later one like it, without saying so again)" << std::endl;
  }
  return false;
}

// initialize a storage session with a caller-defined file allocation method
template <typename FileAllocMethod>
ProcessTxnF initStorageSession(const std::shared_ptr<Session>& s, const std::string& dirPfx, storage::PipeQOS, storage::CommitMethod cm, const storage::statements& stmts, hobbes::StoredSeries::StorageMode sm) {
  static std::mutex initMtx; // make sure that only one thread initializes at a time
  std::lock_guard<std::mutex> lk(initMtx);

  // types are read through plain pointers here and in what this calls, outside
  // of any compile, and another connection may be about to compact the type
  // memo (see compactMTypeMemory)
  hlock compiling;

  checkStatements(stmts);

  cc* c = loggerCompiler();

  // this compiler serves every session and is never destroyed. If this one is
  // refused, don't have the type classes hold on to the types it declared
  struct ForgetUnlessReady {
    cc*  c;
    bool ready;
    ~ForgetUnlessReady() { if (!this->ready) { this->c->forgetResolutions(); } }
  } resolutions{c, false};

  // a type that can't be stored is mostly found out here, for every statement
  // before anything is bound or compiled for one of them, since all of that
  // stays in this compiler. (What type classes generate to store a type they
  // accept stays too, and keeps that type, if a later statement is refused.)
  for (const auto& stmt : stmts) {
    const MonoTypePtr pty = decode(stmt.type);
    StoredSeries::seriesTypeDesc(sm, c, pty, statementBatchLength(c, stmt.name, pty, sm));
  }

  FileAllocMethod sfileTxn(dirPfx, cm, stmts, sm);
  s->db = sfileTxn.file();
 
  // allocate space for every log statement
  Variant::Members txnEntries;

  for (const auto& stmt : stmts) {
    // names and types were validated up front by checkStatements, before
    // any storage file was created
    MonoTypePtr pty = decode(stmt.type);
    out << " ==> " << stmt.name << " :: " << show(pty) << " (#" << stmt.id << ")" << std::endl;
    if (s->streams.size() <= stmt.id) {
      s->streams.resize(stmt.id + 1);
      s->writeFns.resize(stmt.id + 1);
    }

    auto ss = std::make_unique<StoredSeries>(c, s->db, stmt.name, pty, statementBatchLength(s->db, c, stmt.name, pty, sm), sm);
    std::string writefn = "write_" + str::from(hobbes::time()) + "_" + stmt.name;
    ss->bindAs(c, writefn);

    s->writeFns[stmt.id] = c->compileFn<bool(storage::Transaction*)>("txn", "hstoreStore(txn, " + writefn + ")");

    txnEntries.push_back(Variant::Member(stmt.name, fileRefTy(ss->storageType()), stmt.id));
    s->streams[stmt.id] = ss.release();
  }

  if (sm != hobbes::StoredSeries::Compressed) {
    out << " ==> " << indexSeriesName(cm) << " :: <any of the above>" << std::endl;
    s->streams.push_back(new StoredSeries(c, s->db, indexSeriesName(cm), indexSeriesType(c, cm, txnEntries), seriesBatchLength));
  }

  // store extra statement 'metadata'
  if (!s->db->isDefined(statementTableName)) {
    array<Stmt>* slss = s->db->define<Stmt>(statementTableName, stmts.size());
    for (size_t i = 0; i < stmts.size(); ++i) {
      Stmt& sstmt   = slss->data[i];
      sstmt.name    = s->db->store(stmts[i].name);
      sstmt.flags   = stmts[i].flags;
      sstmt.display = s->db->store(stmts[i].fmtstr);
      sstmt.file    = s->db->store(stmts[i].file);
      sstmt.line    = stmts[i].line;
    }
    slss->size = stmts.size();
    s->db->unmap(slss);
  }

  // now our file is fully prepared, make note of the final filename
  std::string fpath = sfileTxn.ready();
  s->ownsDB = true;
  resolutions.ready = true;
  out << "finished preparing statements, writing data to '" << fpath << "'" << std::endl;

  // and now we can write transactions to this prepared state
  // if auto-commit is used, we don't need to correlate statements in a transaction
  // else we should also track the statements that are logged and store data to correlate them per transaction
  if (sm == hobbes::StoredSeries::Compressed) {
    return
      [s](storage::Transaction& txn) {
        while (txn.canRead(sizeof(uint32_t))) {
          uint32_t id = txn.read<uint32_t>();
          if (!knownStatement(s.get(), id) || !storeStatement(s.get(), &txn, id)) {
            break;
          }
        }
        resetMemoryPool();
        s->db->signalUpdate();
      };
  } else if (cm == storage::AutoCommit) {
    return
      [s](storage::Transaction& txn) {
        while (txn.canRead(sizeof(uint32_t))) {
          uint32_t id = txn.read<uint32_t>();
          if (!knownStatement(s.get(), id)) {
            break;
          }
          // this is stored whole as a variant: a tag, padding and a file reference
          struct { uint32_t tag, pad; long ref; } log = {id, 0, static_cast<long>(s->streams[id]->writePosition())};
          if (!storeStatement(s.get(), &txn, id)) {
            break;
          }
          s->streams.back()->record(&log, false);
        }
        resetMemoryPool();
        s->db->signalUpdate();
      };
  } else {
    s->txnScratch.reserve(1000);

    return
      [s](storage::Transaction& txn) {
        long txnTime = hobbes::time()/1000;
        s->txnScratch.push_back(0); // initially assume we will write no entries

        while (txn.canRead(sizeof(uint32_t))) {
          uint32_t id = txn.read<uint32_t>();
          if (!knownStatement(s.get(), id)) {
            break;
          }
          const size_t ref = s->streams[id]->writePosition();
          if (!storeStatement(s.get(), &txn, id)) {
            break;
          }
          s->txnScratch.push_back(id);
          s->txnScratch.push_back(ref);
        }

        s->txnScratch[0] = (s->txnScratch.size()-1) / 2;
        std::pair<long, void*> MockTxn(txnTime, &s->txnScratch[0]);
        s->streams.back()->record(&MockTxn, false);
        s->txnScratch.clear();
        resetMemoryPool();
        s->db->signalUpdate();
      };
  }
}

// support merging log session data where type structures are identical
class SessionGroup {
public:
  virtual ~SessionGroup() = default;
  virtual ProcessTxnF appendStorageSession(const std::string& dirPfx, hobbes::storage::PipeQOS qos, hobbes::storage::CommitMethod cm, const hobbes::storage::statements& stmts) = 0;
  virtual bool hasSessionReadyFor(const hobbes::storage::statements& stmts) = 0;
  virtual hobbes::StoredSeries::StorageMode storageMode() const = 0;
};

class ConsolidateGroup : public SessionGroup {
public:
  ConsolidateGroup(hobbes::StoredSeries::StorageMode sm) : sm(sm) {
  }

  ProcessTxnF appendStorageSession(const std::string& dirPfx, hobbes::storage::PipeQOS qos, hobbes::storage::CommitMethod cm, const hobbes::storage::statements& stmts) override {
    return csfn(session(dirPfx, qos, cm, stmts));
  }

  hobbes::StoredSeries::StorageMode storageMode() const override { return this->sm; }

  bool hasSessionReadyFor(const hobbes::storage::statements& stmts) override {
    std::lock_guard<std::mutex> slock(this->m);
    return std::any_of(this->sessions.begin(), this->sessions.end(), [&stmts](const std::unique_ptr<CSession>& cs) { return cs->ready && sameLogSpace(stmts, cs->stmts); });
  }
private:
  struct CSession {
    std::string                   dirPfx;
    hobbes::storage::PipeQOS      qos;
    hobbes::storage::CommitMethod cm;
    hobbes::storage::statements   stmts;
    std::shared_ptr<Session>      s;
    std::mutex                    sm;
    ProcessTxnF                   sproc;
    std::atomic<bool>             failed{false}; // has storing a transaction thrown?
    bool                          ready = false; // are 's' and 'sproc' set? (guarded by the group's 'm')
  };
  std::vector<std::unique_ptr<CSession>> sessions;
  std::mutex                             m;
  std::condition_variable                prepared; // a session became ready, or was dropped

  // the session that a connection with this description should have, if there
  // is one (with 'm' held)
  CSession* find(const std::string& dirPfx, hobbes::storage::CommitMethod cm, const hobbes::storage::statements& stmts) const {
    for (const auto& cs : this->sessions) {
      // (a session that has failed is finished: this connection starts a new one, with a new file)
      if (!cs->failed && dirPfx == cs->dirPfx && cm == cs->cm && sameLogSpace(stmts, cs->stmts)) {
        return cs.get();
      }
    }
    return nullptr;
  }

  hobbes::StoredSeries::StorageMode sm;

  // find the session for a connection, or prepare one (with 'm' not held: this
  // can wait for another connection to prepare it, and locks 'm' itself)
  CSession* session(const std::string& dirPfx, hobbes::storage::PipeQOS qos, hobbes::storage::CommitMethod cm, const hobbes::storage::statements& stmts) {
    CSession* session = nullptr;
    {
      std::unique_lock<std::mutex> slock(this->m);
      while (CSession* cs = find(dirPfx, cm, stmts)) {
        if (cs->ready) {
          return cs;
        }
        // another connection is preparing this session: wait for that, then
        // look again, since it may have failed and be gone
        this->prepared.wait(slock);
      }

      // preparing a session compiles code for its types, which can take a
      // while. The group isn't locked for that, so that a connection can join
      // a session that is ready; the session is entered first, so that a
      // connection that needs the same one doesn't start a second
      auto cs = std::make_unique<CSession>();
      cs->dirPfx = dirPfx;
      cs->qos    = qos;
      cs->cm     = cm;
      cs->stmts  = stmts;
      session    = cs.get();
      this->sessions.push_back(std::move(cs));
    }

    // (after the failed session and what it holds are gone, if it fails)
    CompactMTypeMemoryAtExit compactAfter;
    try {
      auto s     = std::make_shared<Session>();
      auto sproc = initStorageSession<AppendFirstMatchingFile>(s, dirPfx, qos, cm, stmts, this->sm);

      std::lock_guard<std::mutex> slock(this->m);
      session->s     = std::move(s);
      session->sproc = std::move(sproc);
      session->ready = true;
    } catch (...) {
      {
        std::lock_guard<std::mutex> slock(this->m);
        this->sessions.erase(std::find_if(this->sessions.begin(), this->sessions.end(), [session](const std::unique_ptr<CSession>& cs) { return cs.get() == session; }));
      }
      this->prepared.notify_all();
      throw;
    }
    this->prepared.notify_all();
    return session;
  }

  // A connection joins a session when it would be given that session's file,
  // so sessions are told apart by what files are (variantSpaceMatches above):
  // each statement's position, name, ID and type. Whatever else an init
  // message carries -- the QOS, a statement's flags, format string, source
  // file and line -- is not part of a file's structure, and a connection that
  // differs only there must share the session rather than become a second
  // writer on its file.
  static bool sameLogSpace(const hobbes::storage::statements& lhs, const hobbes::storage::statements& rhs) {
    if (lhs.size() != rhs.size()) {
      return false;
    }
    for (size_t i = 0; i < lhs.size(); ++i) {
      if (lhs[i].name != rhs[i].name || lhs[i].id != rhs[i].id || lhs[i].type != rhs[i].type) {
        return false;
      }
    }
    return true;
  }

  ProcessTxnF csfn(CSession* joined) {
    return 
      [this, cs = joined](storage::Transaction& txn) mutable {
        std::unique_lock<std::mutex> slock(cs->sm);

        // An error while storing a transaction ends the connection that sent
        // it, but this session is shared and would carry on: with whatever
        // the interrupted transaction left half-written, and after an error
        // that says its file can't be relied on (it could not grow, or what
        // is stored in it could not be loaded). So the first error ends the
        // session, and it is not given to another connection. It keeps its
        // file open and locked, so the session that replaces it starts a
        // fresh file.
        //
        // The other connections that had it did nothing wrong, so they move
        // to the session that replaces it: the first to get here starts it,
        // and the rest find it. (Each time around, another connection has
        // ended the session that this one had just been given.)
        while (cs->failed) {
          slock.unlock();
          cs = session(cs->dirPfx, cs->qos, cs->cm, cs->stmts);
          slock = std::unique_lock<std::mutex>(cs->sm);
        }
        try {
          cs->sproc(txn);
        } catch (...) {
          cs->failed = true;
          throw;
        }
      };
  }
};

class SimpleGroup : public SessionGroup {
public:
  SimpleGroup(hobbes::StoredSeries::StorageMode sm) : sm(sm) {
  }

  ProcessTxnF appendStorageSession(const std::string& dirPfx, hobbes::storage::PipeQOS qos, hobbes::storage::CommitMethod cm, const hobbes::storage::statements& stmts) override {
    CompactMTypeMemoryAtExit compactAfter; // (after 's' is gone, if this fails)
    auto s = std::make_shared<Session>();
    return initStorageSession<AllocFreshFile>(s, dirPfx, qos, cm, stmts, this->sm);
  }

  hobbes::StoredSeries::StorageMode storageMode() const override { return this->sm; }

  // (each connection has a session of its own)
  bool hasSessionReadyFor(const hobbes::storage::statements&) override { return false; }
private:
  hobbes::StoredSeries::StorageMode sm;
};

SessionGroup* makeSessionGroup(bool consolidate, hobbes::StoredSeries::StorageMode sm) {
  if (consolidate) {
    return new ConsolidateGroup(sm);
  } else {
    return new SimpleGroup(sm);
  }
}

void destroySessionGroup(SessionGroup* sg) {
  delete sg;
}

ProcessTxnF appendStorageSession(SessionGroup* sg, const std::string& dirPfx, hobbes::storage::PipeQOS qos, hobbes::storage::CommitMethod cm, const hobbes::storage::statements& stmts) {
  return sg->appendStorageSession(dirPfx, qos, cm, stmts);
}

bool storesCompressed(const SessionGroup* sg) {
  return sg->storageMode() == hobbes::StoredSeries::Compressed;
}

bool hasSessionReadyFor(SessionGroup* sg, const hobbes::storage::statements& stmts) {
  return sg->hasSessionReadyFor(stmts);
}

}

