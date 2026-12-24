/********************************
 * file : a system for persisting hobbes data
 ********************************/

#ifndef HOBBES_DB_FILE_HPP_INCLUDED
#define HOBBES_DB_FILE_HPP_INCLUDED

#include <hobbes/lang/type.H>
#include <hobbes/lang/tylift.H>
#include <string>

namespace hobbes {

// is this file a db file?
bool isDBFile(const std::string&);

// is this type stored the same way as an array (unpredictable size)?
const Array* storedAsArray(const MonoTypePtr&);

// is this type stored as a 'darray' (old style arrays stored "up to" size)
bool storedAsDArray(const MonoTypePtr&);
// ... and if it is, how much storage does each of its elements take?
size_t storedDArrayElemSize(const MonoTypePtr&);
MonoTypePtr darrayty(const MonoTypePtr&);

// can a value of this type be loaded out of a file (is all of it kept in the file, with file references to whatever is stored elsewhere)?
bool isStorableType(const MonoTypePtr&);

// a file reference is an index into a file where we can find a value of type T (like a pointer)
template <typename T>
  struct fileref {
    uint64_t index;

    fileref<T>& operator=(const fileref<T>& x) {
      this->index = x.index;
      return *this;
    }

    fileref(uint64_t index = 0) : index(index) {
    }
    fileref(const fileref<T>&) = default;

    bool operator==(const fileref<T>& rhs) const {
      return this->index == rhs.index;
    }
  };

template <typename T, bool InStruct>
  struct lift< fileref<T>, InStruct > {
    static MonoTypePtr type(typedb& tenv) {
      return fileRefTy(lift<T, false>::type(tenv));
    }
  };

// a dbseq is a linked list sequence just like 'seq' except that its links are file offsets rather than memory offsets
template <typename T>
  struct dbseq {
    using link_t = fileref<dbseq<T> *>;
    using cons_t = std::pair<T, link_t>;
    using rep_t = variant<unit, cons_t>;

    rep_t data;

    dbseq() : data(unit()) { }
    dbseq(const T& x, link_t xs) : data(cons_t(x, xs)) { }

    bool empty() const { return get<unit>(this->data) != 0; }
    const cons_t* head() const { return get<cons_t>(this->data); }
  };

template <typename T, bool InStruct>
  struct lift<dbseq<T>*, InStruct> {
    static MonoTypePtr type(typedb& tenv) {
      // ^x.()+T*x@n
      MonoTypePtr tlink = fileRefTy(tvar("x"));
      MonoTypePtr tcons = tuplety(list(lift<T, true>::type(tenv), tlink));

      return MonoTypePtr(Recursive::make("x", MonoTypePtr(Variant::make(list(Variant::Member(".f0", primty("unit"), 0), Variant::Member(".f1", tcons, 1))))));
    }
  };

// determine representation type (this is necessary to differentiate types represented by value or reference)
template <typename T>
  struct frefty {
    using type = T;
    using ptr = T *;
  };

template <typename T>
  struct frefty< array<T> > {
    using type = array<T> *;
    using ptr = array<T> *;
  };

template <typename T>
  struct frefty< array<T>* > {
    using type = array<T> *;
    using ptr = array<T> *;
  };

template <typename T>
  struct frefty< dbseq<T> > {
    using type = dbseq<T> *;
    using ptr = dbseq<T> *;
  };

template <typename T>
  struct frefty< dbseq<T>* > {
    using type = dbseq<T> *;
    using ptr = dbseq<T> *;
  };

template <typename T>
  struct frefty< recursive<T> > {
    using type = recursive<T> *;
    using ptr = recursive<T> *;
  };

template <typename T>
  struct frefty< recursive<T>* > {
    using type = recursive<T> *;
    using ptr = recursive<T> *;
  };

// common typedefs
using strref = fileref<array<char> *>;

// what is the size of a type as represented in storage?
size_t storageSizeOf(const MonoTypePtr&);

// the main compiler interface (no need to import its full definition here)
class cc;

// data file details are internally defined
namespace fregion { struct imagefile; }
using imagefile = fregion::imagefile;

// a db reader can only read data from a file
class reader {
public:
  reader(imagefile*);
  reader(const std::string&);
  virtual ~reader();

  imagefile* fileData() const;
  const std::string& file() const;
  size_t size() const;

  // get a description of the type signature of this file
  MonoTypeSubst signature() const;

  // find a named variable within this file (and assert that it has a certain type)
  template <typename T>
    typename frefty<T>::ptr lookup(const std::string& vn) const {
      return reinterpret_cast<typename frefty<T>::ptr>(unsafeLookup(vn, lift< typename frefty<T>::type, false >::type(nulltdb)));
    }
 
  // determine the file offset of a stored value
  template <typename T>
    fileref< typename frefty<T>::type > offsetOf(const T* x) const {
      return fileref< typename frefty<T>::type >(unsafeOffsetOf(lift< typename frefty<T>::type, false >::type(nulltdb), reinterpret_cast<const void*>(x)));
    }

  // load an anonymous stored value
  template <typename T>
    typename frefty<T>::ptr load(const fileref<T>& x) {
      return reinterpret_cast<typename frefty<T>::ptr>(unsafeLoad(lift< typename frefty<T>::type, false >::type(nulltdb), x.index));
    }

  // indicate that we're finished with some mapped memory
  template <typename T>
    void unmap(T* x) {
      unsafeUnload(x, sizeof(T));
    }

  template <typename T>
    void unmap(array<T>* xs) {
      unsafeUnloadArray(xs, sizeof(T));
    }
private:
  using StoredOffsets = std::vector<uint64_t>;
  using StoredOffsetElemSizes = std::vector<size_t>;
  using StoredOffsetSizes = std::vector<size_t>;

  StoredOffsets     storedOffsets;
  StoredOffsetSizes storedOffElemSizes;
  StoredOffsetSizes storedOffDElemSizes;
  StoredOffsetSizes storedOffSizes;
public:
  // to speed up dynamic lookups of top-level variables at runtime
  //  (this allows an external user to skip string matching and type structure analysis)
  inline unsigned int pushOffset(uint64_t offset, const MonoTypePtr& ty) {
    auto r = static_cast<unsigned int>(this->storedOffsets.size());
    // a recursive type over an array is stored as an array too, and has to be
    // loaded as one (as the other loaders decide with storedAsArray) for the
    // length it stores to be checked against the file. It is unrolled first so
    // that elements that mention the recursive type itself can still be sized.
    const MonoTypePtr sty   = (is<Recursive>(ty) != nullptr) ? unroll(ty) : ty;
    const Array*      a     = storedAsArray(sty);
    const bool        darr  = (a == nullptr) && storedAsDArray(sty);

    // an array of either kind is marked by its element size plus one (its
    // elements may have no size), anything else is a plain value
    // (a type may have no size to give, so all are worked out before any is kept)
    const size_t esz  = (a != nullptr) ? (1 + storageSizeOf(a->type())) : 0;
    const size_t desz = darr ? (1 + storedDArrayElemSize(sty)) : 0;
    const size_t sz   = ((a != nullptr) || darr) ? 0 : storageSizeOf(ty);

    this->storedOffsets.push_back(offset);
    this->storedOffElemSizes.push_back(esz);
    this->storedOffDElemSizes.push_back(desz);
    this->storedOffSizes.push_back(sz);
    return r;
  }

  inline void* unsafeLoadStoredOffset(unsigned int o) const {
    if (this->storedOffElemSizes[o] > 0) {
      return unsafeLoadArray(this->storedOffsets[o], this->storedOffElemSizes[o]-1);
    } else if (this->storedOffDElemSizes[o] > 0) {
      return unsafeLoadDArray(this->storedOffsets[o], this->storedOffDElemSizes[o]-1);
    } else {
      return unsafeLoad(this->storedOffsets[o], this->storedOffSizes[o]);
    }
  }

  inline void storedOffsetDetails(unsigned int o, uint64_t* offset, size_t* sz) const {
    *offset = this->storedOffsets[o];
    *sz     = this->storedOffSizes[o];
  }
public:
  // for debugging, show the state of parts of this file and its data structures
  void showFileSummary(std::ostream&) const;
  void showEnvironment(std::ostream&) const;
  void showMappings(std::ostream&,size_t) const;
  void showPageTable(std::ostream&,size_t) const;
  void show(std::ostream&) const;
public:
  // be careful using these, they require that types are used correctly at runtime
  bool isDefined(const std::string&) const;
  void* unsafeLookup(const std::string&, const MonoTypePtr&) const;
  uint64_t unsafeLookupOffset(const std::string&, const MonoTypePtr&) const;
  uint64_t unsafeOffsetOf(const MonoTypePtr&, const void*) const;
  uint64_t unsafeOffsetOfVal(bool,const void*) const;
  void* unsafeLoad(const MonoTypePtr&, uint64_t) const;
  void* unsafeLoad(uint64_t,size_t) const;
  void* unsafeLoadArray(uint64_t,size_t) const;
  void* unsafeLoadDArray(uint64_t,size_t) const;
  void unsafeUnload(void*, size_t);
  void unsafeUnloadDArray(void*);
  void unsafeUnloadArray(void*,size_t);

  uint64_t unsafeDArrayCapacity(uint64_t) const;

  int unsafeGetFD() const;
public:
  // helpful diagnostic functions
  using PageEntry = std::pair<uint8_t, short>;
  using PageEntries = array<PageEntry>;

  PageEntries* pageEntries() const;
protected:
  imagefile* fdata;

  struct SBinding {
    MonoTypePtr type;
    uint64_t    offset;
  };
  using SBindings = std::unordered_map<std::string, SBinding>;
  SBindings sbindings;
  void addSBinding(const std::string&, const MonoTypePtr&, uint64_t);
};

// whether a writer takes its file for itself as it opens it (see openFile in fregion.H)
enum class WriterAccess { shared, exclusive };

// a db writer has exclusive access to write data into a file (and may read as well)
class writer : public reader {
public:
  writer(const std::string&);
  writer(const std::string&, WriterAccess);

  // typed top-level allocation out of this file
  template <typename T>
    T* define(const std::string& vn) {
      return reinterpret_cast<T*>(unsafeDefine(vn, lift<T, true>::type(nulltdb)));
    }

  template <typename T>
    array<T>* define(const std::string& vn, size_t len) {
      return reinterpret_cast<array<T>*>(unsafeDefineArray(vn, lift<T, true>::type(nulltdb), len));
    }

  // typed anonymous allocation out of this file
  template <typename T>
    T* store() {
      return reinterpret_cast<T*>(unsafeStore(lift<T, true>::type(nulltdb)));
    }

  template <typename T>
    array<T>* store(size_t len) {
      return reinterpret_cast<array<T>*>(unsafeStoreArray(storageSizeOf(lift<T, true>::type(nulltdb)), len));
    }

  // convenience methods for anonymous storage of arrays
  fileref<array<char>*> store(const char*, size_t);
  fileref<array<char>*> store(const char*);
  fileref<array<char>*> store(const array<char>*);
  fileref<array<char>*> store(const std::string&);

  template <typename TIter>
    fileref<array<typename std::iterator_traits<TIter>::value_type>*> store(TIter b, TIter e) {
      using T = typename std::iterator_traits<TIter>::value_type;
      size_t len = e - b;
      array<T>* r = store<T>(len);
      for (size_t i = 0; i < len; ++i) {
        r->data[i] = *b;
        ++b;
      }
      r->size = len;
      auto result = offsetOf(r);
      unmap(r);
      return result;
    }
public:
  // be careful using these, they require that types are used correctly at runtime
  void* unsafeDefine(const std::string&, const MonoTypePtr&);
  void* unsafeDefineDArray(const std::string&, const MonoTypePtr&, size_t);
  void* unsafeDefineArray(const std::string&, const MonoTypePtr&, size_t);

  void* unsafeStore(const MonoTypePtr&);

  void*    unsafeStore(size_t sz, size_t align);
  uint64_t unsafeStoreToOffset(size_t sz, size_t align);

  void*    unsafeStoreDArray(size_t, size_t);
  uint64_t unsafeStoreDArrayToOffset(size_t, size_t);
  void*    unsafeStoreArray(size_t, size_t);
  uint64_t unsafeStoreArrayToOffset(size_t, size_t);

  void signalUpdate();
private:
  void* allocNamed(const std::string&, const MonoTypePtr&, size_t);
  void* allocAnon(size_t sz, size_t align);
};

// a utility function to create all implied directories in a path (used by uniqueFilename, writer)
void ensureDirExists(const std::string&);

// a utility function for safely generating new files
std::string uniqueFilename(const std::string& prefix, const std::string& suffix);

// a utility function for safely moving to new files
std::string moveToUniqueFilename(const std::string& oldpath, const std::string& fprefix, const std::string& fsuffix);

// is this a name that uniqueFilename / moveToUniqueFilename make for a prefix & suffix?
// (the prefix, a dash, a number and the suffix, and nothing else)
bool isUniqueFilename(const std::string& path, const std::string& fprefix, const std::string& fsuffix);

// a utility function for safely appending to existing files
//   a writer assumes that it alone writes its file, but nothing in a file says that it is being written
//   this takes the file for the writer (until the writer is destroyed) and returns true,
//   or returns false without waiting if another writer, in this process or another, has taken it
bool lockForWriting(writer*);

// make it easy to bind files
template <>
  struct liftValue< reader* > {
    static MonoTypePtr type(typedb&, reader* r) {
      MonoTypeSubst fdefs = r->signature();
      Record::Members ms;
      for (const auto& m : fdefs) {
        ms.push_back(Record::Member(m.first, m.second));
        r->pushOffset(r->unsafeLookupOffset(m.first, m.second), m.second);
      }
      return tapp(primty("file"), list(tlong(0), MonoTypePtr(Record::make(ms))));
    }
  };

template <>
  struct liftValue< writer* > {
    static MonoTypePtr type(typedb&, writer* w) {
      MonoTypeSubst fdefs = w->signature();
      Record::Members ms;
      for (const auto& m : fdefs) {
        ms.push_back(Record::Member(m.first, m.second));
        w->pushOffset(w->unsafeLookupOffset(m.first, m.second), m.second);
      }
      return tapp(primty("file"), list(tlong(1), MonoTypePtr(Record::make(ms))));
    }
  };

}

#endif

