
#include <algorithm>
#include <atomic>
#include <cerrno>
#include <climits>
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <deque>
#include <hobbes/db/file.H>
#include <hobbes/db/signals.H>
#include <hobbes/events/events.H>
#include <hobbes/hobbes.H>
#include <hobbes/util/os.H>
#include <set>
#include <utility>
#include <vector>

#ifdef BUILD_LINUX
#include <sys/inotify.h>
#endif

namespace hobbes {

// imported from 'bindings' (some refactoring might be good here)
using FRefT = std::pair<MonoTypePtr, ExprPtr>;
FRefT assumeFRefT(const MonoTypePtr&, const LexicalAnnotation&);

MonoTypePtr injFileReferences(const MonoTypePtr&, const ExprPtr&);

// raise a signal when a particular range of bytes in a file have been changed
// (and include the reference to the file offset that changed)
using ChangeSignal = bool (*)(long);
using ChangeSignals = std::set<ChangeSignal>;

using bytes = std::vector<uint8_t>;

enum BROffsetType : uint8_t { Binding=0, DArray=1, Value=2 };

struct ByteRangeWatch {
  BROffsetType           offType;
  const volatile size_t* mappedm;
  size_t                 oldValue;
  ChangeSignals          fs;
};

using ByteRangeWatches = std::map<uint64_t, ByteRangeWatch>;

struct FileWatch {
  std::string      filePath;
  int              fd;
  ByteRangeWatches byteRangeWatches;
};

void sweepFileWatch(FileWatch& fw) {
  // if we get a signal to read, we should be able to read everything up to the signal
  std::atomic_thread_fence(std::memory_order_acquire);

  // check whether any value updates signal changes
  for (auto brwi = fw.byteRangeWatches.begin(); brwi != fw.byteRangeWatches.end();) {
    auto&           brwp = *brwi;
    ByteRangeWatch& brw  = brwp.second;

    size_t newValue = *brw.mappedm;
    if (newValue != brw.oldValue) {
      size_t ref = brw.offType==BROffsetType::DArray ? (brwp.first - sizeof(size_t)) : brw.offType==BROffsetType::Binding ? newValue : brwp.first;
      brw.oldValue = newValue;

      for (auto f = brw.fs.begin(); f != brw.fs.end();) {
        if ((*f)(ref)) {
          ++f;
        } else {
          brw.fs.erase(f++);
        }
      }
    }

    if (!brw.fs.empty()) {
      ++brwi;
    } else {
      fw.byteRangeWatches.erase(brwi++);
    }
  }
}

// (a deque: a signal handler that is called while a file is checked may watch
//  another file, and adding that one must not move the one being checked)
using FileWatches = std::deque<FileWatch>;

// which watched files have to be checked for an event read from a queue of
// file change events (the half-open range of their indexes)?
//
// The event is the system's account, not ours: the watch that it names has to
// be one that we have, and it may name none at all.
std::pair<size_t, size_t> fileWatchesToSweep(long wd, bool overflowed, bool removed, size_t watchCount) {
  if (overflowed) {
    // events were dropped, we can't know for which files: check them all
    // (a check just compares what's stored with what was last seen, so files that haven't changed raise nothing)
    return std::pair<size_t, size_t>(0, watchCount);
  } else if (removed || wd < 0 || static_cast<size_t>(wd) >= watchCount) {
    // the watch is gone, or was never one of ours
    return std::pair<size_t, size_t>(0, 0);
  } else {
    return std::pair<size_t, size_t>(static_cast<size_t>(wd), static_cast<size_t>(wd) + 1);
  }
}

#ifdef BUILD_LINUX
// on Linux, we can use inotify to watch for file updates
struct SystemWatch {
  int         fd;
  FileWatches fileWatches;

  SystemWatch() : fd(-1) {
    fd = inotify_init();
    if (fd < 0) {
      throw std::runtime_error("Failed to initialize inotify (" + std::string(strerror(errno)) + ")");
    }

    registerEventHandler
    (
      fd,
      [](int fd, void* self) {
        // take every event that's ready (at least one whole event always fits here)
        // only files are watched, so no event should carry a name, but none is assumed to be without one
        char buf[16 * (sizeof(inotify_event) + NAME_MAX + 1)];
        ssize_t rc = read(fd, buf, sizeof(buf));
        if (rc <= 0) {
          return; // nothing was read, so there's no event to look at
        }

        auto*        w = reinterpret_cast<SystemWatch*>(self);
        const size_t n = static_cast<size_t>(rc);
        size_t       i = 0;
        while (n - i >= sizeof(inotify_event)) {
          // (copied out of the buffer: it's bytes, with no alignment promised past the first event)
          int      wd   = -1;
          uint32_t mask = 0;
          uint32_t len  = 0;
          memcpy(&wd,   buf + i + offsetof(inotify_event, wd),   sizeof(wd));
          memcpy(&mask, buf + i + offsetof(inotify_event, mask), sizeof(mask));
          memcpy(&len,  buf + i + offsetof(inotify_event, len),  sizeof(len));

          i += sizeof(inotify_event);
          if (len > n - i) {
            break; // not a whole event
          }
          i += len; // (the name, if there is one)

          w->sweep(wd, (mask & IN_Q_OVERFLOW) != 0, (mask & IN_IGNORED) != 0);
        }
      },
      this,
      false
    );
  }

  // check the files that an event is about
  //  (an event doesn't have to name a file that's watched here: when its
  //   queue is full the system drops events and reports that with the watch
  //   descriptor -1, and then any of the files may have changed)
  void sweep(long wd, bool overflowed, bool removed) {
    const auto fws = fileWatchesToSweep(wd, overflowed, removed, this->fileWatches.size());

    // (a signal handler may watch another file while these are checked, so the count isn't fixed)
    for (size_t k = fws.first; k < fws.second && k < this->fileWatches.size(); ++k) {
      sweepFileWatch(this->fileWatches[k]);
    }
  }

  // return the index of the specified watched file structure
  //  (if none exists, make one and return that one)
  size_t watchedFile(const std::string& path, int pfd) {
    for (size_t i = 0; i < this->fileWatches.size(); ++i) {
      if (this->fileWatches[i].fd == pfd) {
        return i;
      }
    }

    int wf = inotify_add_watch(this->fd, path.c_str(), IN_MODIFY | IN_CREATE | IN_DELETE);
    if (wf < 0) {
      throw std::runtime_error("failed to watch file: " + path + " (" + strerror(errno) + ")");
    }

    if (this->fileWatches.size() <= static_cast<size_t>(wf)) {
      this->fileWatches.resize(wf + 1);
    }

    this->fileWatches[wf].filePath = path;
    this->fileWatches[wf].fd       = pfd;

    return wf;
  }

  FileWatch& fileWatch(reader* r) {
    return this->fileWatches[watchedFile(r->file(), r->unsafeGetFD())];
  }
};

SystemWatch* watcher() {
  thread_local static SystemWatch w;
  return &w;
}
#elif defined(BUILD_OSX)
struct SystemWatch {
  FileWatches fileWatches;

  SystemWatch() {
  }

  static SystemWatch* watcher() {
    thread_local static SystemWatch w;
    return &w;
  }

  // return the index of the specified watched file structure
  //  (if none exists, make one and return that one)
  size_t watchedFile(const std::string& path, int pfd) {
    for (size_t i = 0; i < this->fileWatches.size(); ++i) {
      if (this->fileWatches[i].fd == pfd) {
        return i;
      }
    }

    size_t wf = this->fileWatches.size();
    this->fileWatches.resize(wf + 1);

    this->fileWatches[wf].filePath = path;
    this->fileWatches[wf].fd       = pfd;

    registerEventHandler
    (
      pfd,
      [](int fd, void* idx) {
        sweepFileWatch(watcher()->fileWatches[(size_t)idx]);
      },
      (void*)wf,
      true /* EVFILT_VNODE */
    );

    return wf;
  }

  FileWatch& fileWatch(reader* r) {
    return this->fileWatches[watchedFile(r->file(), r->unsafeGetFD())];
  }
};

SystemWatch* watcher() {
  return SystemWatch::watcher();
}
#endif

using IsArrOldVal = std::pair<uint8_t, uint64_t>;
using OffsetData = std::pair<uint64_t, IsArrOldVal>;
using FileWatchData = std::pair<const array<char> *, const array<OffsetData> *>;

const array<FileWatchData>* fileWatchData() {
  const SystemWatch&    w = *watcher();
  array<FileWatchData>* r = makeArray<FileWatchData>(w.fileWatches.size());
  for (size_t i = 0; i < r->size; ++i) {
    const FileWatch& fw = w.fileWatches[i];

    r->data[i].first = makeString(fw.filePath);

    array<OffsetData>* od = makeArray<OffsetData>(fw.byteRangeWatches.size());
    size_t j = 0;
    for (const auto& brwp : fw.byteRangeWatches) {
      const ByteRangeWatch& brw = brwp.second;

      od->data[j].first         = brwp.first;
      od->data[j].second.first  = static_cast<uint8_t>(brw.offType);
      od->data[j].second.second = brw.oldValue;

      ++j;
    }
    r->data[i].second = od;
  }
  return r;
}

// add a byte-range signal for a file
void addFileSignal(long file, long off, long sz, uint8_t offType, ChangeSignal f) {
  FileWatch& fw = watcher()->fileWatch(reinterpret_cast<reader*>(file));

  // (loaded before the watch is recorded: a load that is refused must not
  //  leave a watch with nothing mapped for the next sweep to read through)
  const auto ot = static_cast<BROffsetType>(offType);
  const volatile size_t* mappedm = nullptr;
  if (ot == BROffsetType::DArray) {
    // only the array's length is read through this mapping (whoever is signalled loads the elements, with their size)
    mappedm = reinterpret_cast<const volatile size_t*>(reinterpret_cast<reader*>(file)->unsafeLoadDArray(off-sizeof(size_t), 0));
  } else {
    // (a word is read through this mapping whatever is watched, and an array's size is given as 0)
    mappedm = reinterpret_cast<const volatile size_t*>(reinterpret_cast<reader*>(file)->unsafeLoad(off, std::max<size_t>(sz, sizeof(size_t))));
  }

  ByteRangeWatch& brw = fw.byteRangeWatches[off];
  brw.offType = ot;
  brw.mappedm = mappedm;
  brw.fs.insert(f);
  brw.oldValue = *brw.mappedm;
}

void addFileSOSignal(long file, unsigned int so, ChangeSignal f) {
  uint64_t offset;
  size_t   sz;
  reinterpret_cast<reader*>(file)->storedOffsetDetails(so, &offset, &sz);
  addFileSignal(file, offset, sz, BROffsetType::Binding, f);
}

const MonoTypePtr& frefType(const MonoTypePtr& fref);

struct addFileSignalF : public op {
  llvm::Value* apply(jitcc* c, const MonoTypes& tys, const MonoTypePtr&, const Exprs& es) override {
    FRefT frt = assumeFRefT(tys[0], es[0]->la());

    llvm::Value* db  = c->compileAtGlobalScope(frt.second);
    llvm::Value* off = c->compile(es[0]);
    llvm::Value* sfn = c->compile(es[1]);

    llvm::Function* f = c->lookupFunction(".addFileSignal");
    if (f == nullptr) { throw std::runtime_error("Expected 'addFileSignal' function as call"); }

    size_t      sz     = 0;
    MonoTypePtr refty  = frefType(tys[0]);
    bool        isDArr = storedAsDArray(refty);

    if (isDArr) {
      sz  = sizeof(long);
      off = withContext([c, off](auto&) { return c->builder()->CreateAdd(off, cvalue(static_cast<long>(sizeof(long)))); });
    } else {
      sz = storageSizeOf(refty);
    }

    return withContext([&](auto&) {
      return fncall(c->builder(), f, f->getFunctionType(), list<llvm::Value*>(db, off, cvalue(static_cast<long>(sz)), cvalue(static_cast<uint8_t>(isDArr ? BROffsetType::DArray : BROffsetType::Value)), sfn));
    });
  }

  PolyTypePtr type(typedb&) const override {
    MonoTypePtr tg0(TGen::make(0));
    MonoTypePtr tg1(TGen::make(1));
    MonoTypePtr fr = fileRefTy(tg0, tg1);
    PolyTypePtr npty(new PolyType(3, qualtype(functy(list(fr, functy(list(fr), primty("bool"))), primty("unit")))));
    return npty;
  }
};

// add signals for top-level file variables
bool pullTypeArg(const std::string& fname, size_t idx, MonoTypePtr* p, const MonoTypePtr& ty) {
  if (const TApp* ap = is<TApp>(ty)) {
    if (const Prim* fn = is<Prim>(ap->fn())) {
      if (fn->name() == fname) {
        if (ap->args().size() > idx) {
          *p = ap->args()[idx];
          return true;
        }
      }
    }
  }
  return false;
}

// alias the file and 'signals' type as a way of getting at top-level file addresses
class signalsF : public op {
  llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr&, const Exprs& es) override {
    return c->compile(es[0]);
  }

  PolyTypePtr type(typedb&) const override {
    MonoTypePtr fty = tapp(primty("file"), list(tgen(0), tgen(1)));
    MonoTypePtr sty = tapp(primty("signals", primty("unit")), list(tgen(1)));
    return polytype(2, qualtype(functy(list(fty), sty)));
  }
};

// add signals for top-level file variables
class AddDBFieldSignal : public HFEliminator {
public:
  bool refine(const TEnvPtr&, const HasField&, MonoTypeUnifier*, Definitions*) override;
  bool satisfied(const TEnvPtr&, const HasField&, Definitions*) const override;
  bool satisfiable(const TEnvPtr&, const HasField&, Definitions*) const override;
  ExprPtr unqualify(const TEnvPtr&, const ConstraintPtr&, const ExprPtr&, Definitions*) const override;
  std::string name() const override;
};

const Record* signalRecord(const MonoTypePtr& r) {
  if (const TApp* ap = is<TApp>(r)) {
    if (const Prim* f = is<Prim>(ap->fn())) {
      if (f->name() == "signals" && ap->args().size() == 1) {
        return is<Record>(ap->args()[0]);
      }
    }
  }
  return nullptr;
}

ExprPtr sigFileExpr(const ExprPtr& e) {
  if (const App* a = is<App>(e)) {
    if (const Var* f = is<Var>(a->fn())) {
      if (f->value() == "signals" && a->args().size() == 1) {
        return a->args()[0];
      }
    }
  }
  throw annotated_error(*e, "Not a file signal expression: " + show(e));
}

// The file's structure is taken from the type of its signals (sty), not from
// what is annotated on the file expression: that expression comes out of a
// type, where it is the type's own copy, shared by everyone who writes the
// same expression (TExpr::make), so it may not be typed at all, or (by a
// TypeOf constraint) typed for another program.
MonoTypePtr sigFnType(const MonoTypePtr& sty, const std::string& fn, const ExprPtr& db) {
  if (const Record* frec = signalRecord(sty)) {
    return functy(list(injFileReferences(frec->member(fn), db)), primty("bool"));
  } else {
    throw annotated_error(*db, "Can't determine signal function type: " + show(db) + "." + fn);
  }
}

bool AddDBFieldSignal::refine(const TEnvPtr&, const HasField& hf, MonoTypeUnifier* u, Definitions*) {
  auto dir   = hf.direction;
  auto rty   = hf.recordType;
  auto fname = hf.fieldName;
  auto fty   = hf.fieldType;

  if (dir == HasField::Write) {
    if (const TString* fn = is<TString>(fname)) {
      if (hf.recordExpr) {
        try {
          size_t uc = u->size();
          mgu(fty, sigFnType(rty, fn->value(), sigFileExpr(hf.recordExpr)), u);
          return uc != u->size();
        } catch (...) {
          return false;
        }
      }
    }
  }
  return false;
}

bool AddDBFieldSignal::satisfied(const TEnvPtr&, const HasField& hf, Definitions*) const {
  auto dir   = hf.direction;
  auto rty   = hf.recordType;
  auto fname = hf.fieldName;
  auto fty   = hf.fieldType;

  if (dir == HasField::Write) {
    if (const TString* fn = is<TString>(fname)) {
      if (hf.recordExpr) {
        try {
          return *fty == *sigFnType(rty, fn->value(), sigFileExpr(hf.recordExpr));
        } catch (...) {
          return false;
        }
      }
    }
  }
  return false;
}

bool AddDBFieldSignal::satisfiable(const TEnvPtr& tenv, const HasField& hf, Definitions* ds) const {
  auto dir   = hf.direction;
  auto rty   = hf.recordType;
  auto fname = hf.fieldName;
  auto fty   = hf.fieldType;

  if (dir != HasField::Write) return false;

  if (is<TString>(fname) != nullptr) {
    if (hf.recordExpr) {
      return !isMonoSingular(fty) || satisfied(tenv, hf, ds);
    } else {
      return is<TVar>(rty) != nullptr;
    }
  } else {
    return is<TVar>(fname) != nullptr;
  }
}

std::string AddDBFieldSignal::name() const { return "db file signal writer"; }

struct ADBFSigUnqualify : public switchExprTyFn {
  const TEnvPtr&       tenv;
  const ConstraintPtr& constraint;
  Definitions*         defs;

  MonoTypePtr          stype;
  HasField::Direction  udir;
  std::string          fname;
  const Record*        frec;
  int                  findex;

  bool unpackConstraint(const ConstraintPtr& cst) {
    HasField hf;
    if (dec(cst, &hf)) {
      if (const TString* lbl = is<TString>(hf.fieldName)) {
        this->stype  = hf.recordType;
        this->udir   = hf.direction;
        this->fname  = lbl->value();
        this->frec   = signalRecord(this->stype);
        this->findex = this->frec->index(this->fname);

        return this->frec != nullptr;
      }
    }
    return false;
  }

  ADBFSigUnqualify(const TEnvPtr& tenv, const ConstraintPtr& cst, Definitions* defs) : tenv(tenv), constraint(cst), defs(defs) {
    if (!unpackConstraint(cst)) {
      throw std::runtime_error("Internal error, unexpected field elimination constraint type: " + show(cst));
    }
  }

  bool expectedObjType(const MonoTypePtr& ty) const {
    return *ty == *this->stype;
  }

  ExprPtr wrapWithTy(const QualTypePtr& qty, Expr* e) const override {
    ExprPtr result(e);
    result->type(removeConstraint(this->constraint, qty));
    ExprPtr aresult(new Assump(result, result->type(), result->la()));
    aresult->type(result->type());
    return aresult;
  }

  ExprPtr with(const Fn* v) const override {
    const Func* fty = is<Func>(v->type()->monoType());
    if (fty == nullptr) {
      throw annotated_error(*v, "Internal error, expected annotated function type");
    }
    return wrapWithTy(v->type(),
      new Fn(
        v->varNames(), 
        switchOf(v->body(), ADBFSigUnqualify(fnFrame(this->tenv, v->varNames(), fty->parameters()), this->constraint, this->defs)),
        v->la()
      )
    );
  }

  ExprPtr with(const Let* v) const override {
    return wrapWithTy(v->type(),
      new Let(
        v->var(),
        switchOf(v->varExpr(),  *this),
        switchOf(v->bodyExpr(), ADBFSigUnqualify(fnFrame(this->tenv, list(v->var()), list(v->varExpr()->type()->monoType())), this->constraint, this->defs)),
        v->la()
      )
    );
  }

  ExprPtr with(const Assign* v) const override {
    const auto& la = v->la();

    // set a signal callback
    if (this->udir == HasField::Write && hasConstraint(this->constraint, v->type())) {
      if (const Proj* mref = is<Proj>(stripAssumpHead(v->left()))) {
        if (mref->field() == this->fname && expectedObjType(mref->record()->type()->monoType())) {
          if (const App* ap = is<App>(stripAssumpHead(mref->record()))) {
            if (const Var* vn = is<Var>(stripAssumpHead(ap->fn()))) {
              if (vn->value() == "signals" && ap->args().size() == 1) {
                return
                  fncall
                  (
                    var(".addFileSOSignal", this->tenv->lookup(".addFileSOSignal")->instantiate(), la),
                    list(
                      fncall(var("unsafeCast", functy(list(ap->args()[0]->type()->monoType()), primty("long")), la), list(ap->args()[0]), la),
                      constant(this->findex, la),
                      fncall(var("unsafeCast", qualtype(functy(list(v->right()->type()->monoType()), functy(list(primty("long")), primty("bool")))), la), list(v->right()), la)
                    ),
                    la
                  );
              }
            }
          }
          throw annotated_error(*mref->record(), "Expected 'signals' application: " + show(mref->record()));
        }
      }
    }
    return wrapWithTy(v->type(), new Assign(switchOf(v->left(), *this), switchOf(v->right(), *this), la));
  }
};

ExprPtr AddDBFieldSignal::unqualify(const TEnvPtr& tenv, const ConstraintPtr& cst, const ExprPtr& e, Definitions* ds) const {
  return switchOf(e, ADBFSigUnqualify(tenv, cst, ds));
}

void initSignalsDefs(FieldVerifier* fv, cc& c) {
  // add signals for top-level file variables
  c.bind(".addFileSOSignal", &addFileSOSignal);
  c.bindLLFunc("signals", new signalsF());
  fv->addEliminator(std::make_shared<AddDBFieldSignal>());

  c.bind(".addFileSignal", &addFileSignal);
  c.bindLLFunc("addFileSignal", new addFileSignalF());

  // allow inspection of the file watch data here
  c.bind("fileWatchData", &fileWatchData);
}

}

