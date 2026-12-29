
#include <hobbes/hobbes.H>
#include <hobbes/fregion.H>
#include <hobbes/db/file.H>
#include <hobbes/db/signals.H>
#include <hobbes/eval/cc.H>
#include <hobbes/util/str.H>
#include <hobbes/util/ptr.H>
#include <cstring>
#include <set>
#include <stdexcept>
#include <sstream>

#include <sys/types.h>
#include <sys/stat.h>
#include <sys/mman.h>
#include <sys/file.h>
#include <fcntl.h>
#include <unistd.h>

using namespace hobbes::fregion;

namespace hobbes {

bool isDBFile(const std::string& f) {
  return isFRegion(f);
}

// does a type represent a 'darray' (the previous storage for all arrays "up to capacity")?
static bool isDArray(const MonoTypePtr& t) {
  if (const TApp* ap = is<TApp>(t)) {
    if (ap->args().size() == 1) {
      if (const Prim* f = is<Prim>(ap->fn())) {
        if (f->name() == "darray") {
          return true;
        }
      }
    }
  }
  return false;
}

// (written as the prelude writes it, an array of the argument's name, so that the
//  layout follows the argument whatever is substituted in it. This used to be an
//  array of 't' itself, which substitution doesn't reach: decode reads that form,
//  as unsafeDefineDArray wrote it to a file, as this one)
MonoTypePtr darrayty(const MonoTypePtr& t) {
  return tapp(primty("darray", tabs(str::strings("a"), arrayty(tvar("a")))), list(t));
}

// the representation of file reference types changed after v0
struct mapFileRefs : public switchTyFn {
  MonoTypePtr with(const TApp* ap) const override {
    if (ap->args().size() == 2) {
      if (const Prim* f = is<Prim>(ap->fn())) {
        if (f->name() == "fileref") {
          return fileRefTy(switchOf(ap->args()[1], *this));
        }
      }
    }
    return MonoTypePtr(TApp::make(switchOf(ap->fn(), *this), switchOf(ap->args(), *this)));
  }
};

// the representation of stored array types changed after v1
struct mapStoredArrays : public switchTyFn {
  MonoTypePtr with(const Array* a) const override {
    return darrayty(switchOf(a->type(), *this));
  }
};

// translate a stored type by file version
static MonoTypePtr v0_to_v1(const MonoTypePtr& t) {
  return fileRefTy(switchOf(t, mapFileRefs()));
}

static MonoTypePtr v1_to_v2(const MonoTypePtr& t) {
  return switchOf(t, mapStoredArrays());
}

static MonoTypePtr decodeBindingByVersion(uint16_t version, const binding& b) {
  switch (version) {
  case 0:  return v1_to_v2(v0_to_v1(decode(b.type)));
  case 1:  return v1_to_v2(decode(b.type));
  default: return decode(b.type);
  }
}

// for storage, we need to make sure that size is computed slightly differently than for memory
size_t storageSizeOf(const MonoTypePtr& mty) {
  if (is<Recursive>(mty) != nullptr) {
    return sizeOf(unroll(mty));
  } else {
    return sizeOf(mty);
  }
}

// the base interface for reading data archives
//
// the reader owns the file it is given from here on, so if it can't be made
// the file is closed: no destructor runs for a constructor that throws, and a
// file left open would keep its descriptor and its mappings -- and, for a
// writer that took the file as it opened it, the lock, so that the file could
// not be written again (or even be refused for the reason it was refused the
// first time) by any process until this one exited
reader::reader(imagefile* f) : fdata(f) {
  try {
    // just go ahead and map the whole file in
    mapFileData(this->fdata, 0, this->fdata->file_size);

    // and translate bindings
    for (const auto& b : this->fdata->bindings) {
      if (!b.first.empty() && b.first[0] != '.') {
        SBinding sb;
        sb.type   = decodeBindingByVersion(this->fdata->version, b.second.type);

        // the type decoder accepts a type that carries a whole expression, and
        // a file reference that names its file that way ('T@e') keeps it when a
        // field is projected (injFileReferences only completes 'T@?', which is
        // what every writer stores), so that 'load' and the other reference
        // primitives (db/bindings.C) compile and run an expression that came
        // out of the file. Nothing a writer stores needs one, so refuse it here
        // as hog does for the types a producer sends. This is checked after the
        // version translation, which drops the extra argument of a v0 reference
        if (embedsExpression(sb.type)) {
          throw std::runtime_error("Not a valid structured data file, the type of '" + b.first + "' carries an embedded expression: " + this->fdata->path);
        }
        sb.offset = this->fdata->version==0 ? b.second.boffset : b.second.offset;
        this->sbindings[b.first] = sb;
      }
    }
  } catch (...) {
    closeFile(this->fdata);
    this->fdata = nullptr;
    throw;
  }
}

reader::reader(const std::string& path) : reader(openFile(path, true, 0, HFREGION_CURRENT_FILE_FORMAT_VERSION)) {
}

reader::~reader() {
  closeFile(this->fdata);
}

imagefile* reader::fileData() const {
  return this->fdata;
}

const std::string& reader::file() const {
  return this->fdata->path;
}

size_t reader::size() const {
  return this->fdata->file_size;
}

MonoTypeSubst reader::signature() const {
  MonoTypeSubst s;
  for (const auto& b : this->sbindings) {
    s[b.first] = b.second.type;
  }
  return s;
}

bool reader::isDefined(const std::string& vn) const {
  return this->sbindings.find(vn) != this->sbindings.end();
}

void* reader::unsafeLookup(const std::string& vn, const MonoTypePtr& ty) const {
  return unsafeLoad(ty, unsafeLookupOffset(vn, ty));
}

uint64_t reader::unsafeLookupOffset(const std::string& vn, const MonoTypePtr& ty) const {
  auto b = this->sbindings.find(vn);
  if (b == this->sbindings.end()) {
    throw std::runtime_error("Variable undefined in database: " + vn);
  }

  if (*b->second.type == *ty) {
    return b->second.offset;
  } else {
    throw std::runtime_error("Database variable has unexpected type: " + hobbes::show(b->second.type) + " != " + hobbes::show(ty));
  }
}

uint64_t reader::unsafeOffsetOf(const MonoTypePtr& ty, const void* p) const {
  return unsafeOffsetOfVal(isDArray(ty), p);
}

uint64_t reader::unsafeOffsetOfVal(bool isDArr, const void* p) const {
  fallocs::const_iterator fa = gleb(this->fdata->allocs, crcast<char*>(p));
  if (fa == this->fdata->allocs.end()) {
    throw std::runtime_error("No file offset can be determined for unmapped memory");
  } else {
    fmappings::const_iterator fm = this->fdata->mappings.find(fa->second.page);
    if (fm == this->fdata->mappings.end()) {
      throw std::runtime_error("Internal error, inconsistent file mapping state");
    }

    return pageOffset(this->fdata, fm->second.base_page) + (reinterpret_cast<const char*>(p) - fm->second.base) - (isDArr ? sizeof(long) : 0);
  }
}

const Array* storedAsArray(const MonoTypePtr& ty) {
  if (const Recursive* rty = is<Recursive>(ty)) {
    return storedAsArray(rty->recType());
  } else {
    return is<Array>(ty);
  }
}
bool storedAsDArray(const MonoTypePtr& ty) {
  if (const Recursive* rty = is<Recursive>(ty)) {
    return storedAsDArray(rty->recType());
  } else {
    return isDArray(ty);
  }
}
size_t storedDArrayElemSize(const MonoTypePtr& ty) {
  if (isDArray(ty)) {
    return storageSizeOf(is<TApp>(ty)->args()[0]);
  } else if (storedAsDArray(ty)) {
    // (unrolled rather than stepped into, so that elements that mention the recursive type can be sized)
    return storedDArrayElemSize(unroll(ty));
  } else {
    throw std::runtime_error("Internal error, expected darray type: " + hobbes::show(ty));
  }
}

// A value is loaded out of a file by handing out the bytes at its offset as a
// value of its type, so that type has to be one whose values are held entirely
// in those bytes: primitives, and records, variants and fixed-length arrays of
// them, with a file reference (an offset into the same file) to whatever is
// kept elsewhere. A function, a closure, an array or a recursive type inside
// of a value, a file, a process, ... is an address in the memory of the
// process that made it. No writer stores one of those, but the type of a
// stored value is read out of the file too (and for a log, hog had it from
// whoever sent the log statements), and with such a type the bytes of the
// file would be called or followed as addresses by whoever loads them.
namespace {
// The C++ types that can't be the type of a stored value, though a file says
// that one is stored in place.
//
// A value is stored in place as a C++ type where lift<T> knows nothing more
// about T: a struct, a class or a union (writer::define<T> stores any T it is
// given), and the few arithmetic types that have no primitive here (int8_t,
// wchar_t and long double are three). The arithmetic types that lift<T> makes
// a primitive of are never stored that way, and nothing is stored as a void.
// The name of one of those is the name of a C++ type only as what a pointer
// points to, in the type of a function bound over a 'const char*', a 'double*'
// or a 'void*', and such a function reads on from the address that it is given
// for as far as it expects the data to go (a char is a C string).
//
// The others are the types that the functions bound in every compiler take
// apart as pointers: a std::string, a std::string_view, the state of a
// compressed reader or writer. A function bound here over another C++ type
// needs that type in this list (the test
// Storage/NoTypeThatTheLibraryTakesApartIsLoaded fails until it is).
//
// A type that an application binds its own functions over can't be known
// here: see "Structured data files assume a trusted writer" in
// doc/en/security.rst.
template <typename T>
  void addIfLiftedAsPrimitive(std::set<std::string>* names) {
    if (is<Prim>(lift<T, true>::type(nulltdb)) != nullptr) {
      names->insert(str::demangle<T>());
    }
  }
template <typename... Ts>
  void addThoseLiftedAsPrimitives(std::set<std::string>* names) {
    (addIfLiftedAsPrimitive<Ts>(names), ...);
  }

std::set<std::string> namesNeverStoredInPlace() {
  std::set<std::string> names = {
    "std::string",
    "std::string_view",
    "hobbes::UCReader",
    "hobbes::UCWriter",
    "hobbes::DynDModel0"
  };

  // (lift<T> has those two by these names, and a pointer to a pointer to one by its own)
  names.insert(str::demangle<std::string>());
  names.insert(str::demangle<std::string_view>());

  // (by the names that a pointer to one is given, which are the demangler's)
  addThoseLiftedAsPrimitives<
    void, bool, char, signed char, unsigned char, wchar_t, char16_t, char32_t,
    short, unsigned short, int, unsigned int, long, unsigned long, long long, unsigned long long,
    float, double, long double
  >(&names);

  // (not every C++ runtime has the type information that names this one)
  names.insert("__int128");
  return names;
}

// what a C++ type is called, without the qualifiers that the name of what a
// pointer points to can end with ('const char**' points to a 'char const')
std::string unqualifiedCppType(std::string n) {
  static const char* const qualifiers[] = { " const", " volatile", "*", " " };
  for (bool cut = true; cut; ) {
    cut = false;
    for (const char* q : qualifiers) {
      const size_t k = strlen(q);
      if (n.size() >= k && n.compare(n.size() - k, k, q) == 0) {
        n.resize(n.size() - k);
        cut = true;
      }
    }
  }
  return n;
}

bool neverStoredInPlace(const std::string& cppType) {
  static const std::set<std::string> names = namesNeverStoredInPlace();
  return names.count(unqualifiedCppType(cppType)) != 0;
}

struct storedInPlaceF : public switchType<bool> {
  // (each type is looked at once, however many times it is shared)
  mutable std::set<const MonoType*> seen;

  bool storedInPlace(const MonoTypePtr& t) const {
    // aliases and type functions are stored as what they stand for
    // (so a file reference is the offset that it is, whatever it refers to)
    MonoTypePtr rt = repType(t);
    return !this->seen.insert(rt.get()).second || switchOf(rt, *this);
  }

  bool with(const Prim*        ) const override { return true; }
  // a C++ object can be stored in place (writer::define<T> does that for any
  // T it is given), but whether it is says the file, and it can't be one that
  // no writer stores that way
  bool with(const OpaquePtr*  v) const override { return v->storedContiguously() && !neverStoredInPlace(v->name()); }
  bool with(const FixedArray* v) const override { return storedInPlace(v->type()); }
  bool with(const Variant*    v) const override {
    for (const auto& m : v->members()) {
      if (!storedInPlace(m.type)) return false;
    }
    return true;
  }
  bool with(const Record*     v) const override {
    for (const auto& m : v->members()) {
      if (!storedInPlace(m.type)) return false;
    }
    return true;
  }

  // held by address
  bool with(const Array*      ) const override { return false; }
  bool with(const Func*       ) const override { return false; }
  bool with(const Exists*     ) const override { return false; }
  bool with(const Recursive*  ) const override { return false; }

  // no representation at all (the built-in type constructors, for files,
  // processes, lists, ..., are these: the type decoder lets no description
  // give one of them a representation, see validPrimRepresentation)
  bool with(const TApp*       ) const override { return false; }
  bool with(const TVar*       ) const override { return false; }
  bool with(const TGen*       ) const override { return false; }
  bool with(const TAbs*       ) const override { return false; }
  bool with(const TString*    ) const override { return false; }
  bool with(const TLong*      ) const override { return false; }
  bool with(const TExpr*      ) const override { return false; }
};
}

bool isStorableType(const MonoTypePtr& ty) {
  // each type under this one is reduced as it is reached (storedInPlace), and
  // this is asked before the type has been laid out, so those reductions
  // share one budget for their work here as they do in a layout
  // (maxReductionWork, in lang/type.H)
  TypeReductionWork work;
  storedInPlaceF f;

  // (following what reader::unsafeLoad does with each type)
  if (const Array* a = storedAsArray(ty)) {
    return f.storedInPlace(a->type());
  } else if (storedAsDArray(ty)) {
    // known by its name, and loaded as the array of its argument
    MonoTypePtr dty = ty;
    while (const Recursive* rty = is<Recursive>(dty)) {
      dty = rty->recType();
    }
    MonoTypePtr  ety = is<TApp>(dty)->args()[0];
    const Array* a   = is<Array>(repType(dty));
    return a != nullptr && *a->type() == *ety && f.storedInPlace(ety);
  } else if (is<Recursive>(ty) != nullptr) {
    return f.storedInPlace(unroll(ty));
  } else {
    return f.storedInPlace(ty);
  }
}

void* reader::unsafeLoad(const MonoTypePtr& ty, uint64_t pos) const {
  if (pos > this->fdata->file_size) {
    // actually, this will be wrong in general since the writer might have written away from the reader
    throw std::runtime_error("Offset out of range of file");
  } else if (const Array* a = storedAsArray(ty)) {
    return unsafeLoadArray(pos, storageSizeOf(a->type()));
  } else if (storedAsDArray(ty)) {
    return unsafeLoadDArray(pos, storedDArrayElemSize(ty));
  } else {
    return unsafeLoad(pos, storageSizeOf(ty));
  }
}

// the lengths and offsets read below come out of the file, and what they
// reach is what the JIT then dereferences (dbloadv/dbloadarr/dbloaddarr), so
// each is checked against the file's size before it is mapped. Only the typed
// unsafeLoad above checked its offset at all, and none of them checked a
// length: an array length of 0x10000000, or one whose product with the
// element size wrapped to zero, mapped an address outside the file that
// faulted on the first read.
void* reader::unsafeLoad(uint64_t pos, size_t datasz) const {
  return mapFileDataInFile(this->fdata, pos, datasz, "stored value");
}

uint64_t reader::unsafeDArrayCapacity(uint64_t pos) const {
  auto* cap    = reinterpret_cast<uint64_t*>(mapFileDataInFile(this->fdata, pos, sizeof(uint64_t), "stored array capacity"));
  uint64_t  result = *cap;
  unmapFileData(this->fdata, cap, sizeof(uint64_t));
  return result;
}
void* reader::unsafeLoadDArray(uint64_t pos, size_t esz) const {
  // if we're loading a darray, we actually have to read the data size first to know how much to map
  auto* cap    = reinterpret_cast<uint64_t*>(mapFileDataInFile(this->fdata, pos, sizeof(uint64_t), "stored array capacity"));
  uint64_t capacity = *cap;
  unmapFileData(this->fdata, cap, sizeof(uint64_t));

  // the capacity only decides how much is mapped: what comes back is used as
  // an ordinary array, whose first word is its length, and that word comes
  // out of the file as well. The capacity counts itself and the length (see
  // writer::unsafeStoreDArray), so it has to have room for both, and what is
  // left of it bounds the length
  static const uint64_t hdrsz = 2 * sizeof(uint64_t);
  if (capacity < hdrsz) {
    throw std::runtime_error(
      "stored array at offset " + str::from(pos) + " has a capacity of " + str::from(capacity) + " bytes, too small to hold its length"
    );
  }

  // (the capacity is counted from its own word, which is not part of what is
  //  handed out: asking for all of it from the length on refused an array
  //  that ends where its file does)
  const uint64_t mapsz = capacity - sizeof(uint64_t);
  char*    d   = mapFileDataInFile(this->fdata, pos+sizeof(uint64_t), mapsz, "stored array data");
  uint64_t len = *reinterpret_cast<uint64_t*>(d);
  try {
    if (esz == 0) {
      // (no data behind the count, see ensureCountInFile)
      ensureCountInFile(this->fdata, pos + hdrsz, 0, len, "stored array");
    } else if (len > (capacity - hdrsz) / esz) {
      throw std::runtime_error(
        "stored array at offset " + str::from(pos) + " claims " + str::from(len) + " elements of " + str::from(esz) +
        " bytes, past its capacity of " + str::from(capacity) + " bytes"
      );
    }
  } catch (...) {
    unmapFileData(this->fdata, d, mapsz);
    throw;
  }
  return d;
}

void* reader::unsafeLoadArray(uint64_t pos, size_t sz) const {
  auto* lenp   = reinterpret_cast<uint64_t*>(mapFileDataInFile(this->fdata, pos, sizeof(uint64_t), "stored array length"));
  uint64_t len = *lenp;
  unmapFileData(this->fdata, lenp, sizeof(uint64_t));

  // 'sz * len' is what decides how much of the file this array covers, and a
  // length near 2^64 wraps it to something small (or to zero) that passes any
  // check made after the multiplication, so bound the length before it is
  // multiplied by anything
  ensureCountInFile(this->fdata, pos + sizeof(uint64_t), sz, len, "stored array");
  return mapFileDataInFile(this->fdata, pos, sizeof(uint64_t) + sz * len, "stored array");
}

int reader::unsafeGetFD() const {
  return this->fdata->fd;
}

reader::PageEntries* reader::pageEntries() const {
  PageEntries* r = makeArray<PageEntry>(this->fdata->pages.size());
  for (size_t i = 0; i < r->size; ++i) {
    r->data[i].first  = this->fdata->pages[i].type();
    r->data[i].second = this->fdata->pages[i].availBytes();
  }
  return r;
}

void reader::addSBinding(const std::string& vn, const MonoTypePtr& t, uint64_t offset) {
  SBinding sb;
  sb.type   = t;
  sb.offset = offset;
  this->sbindings[vn] = sb;
}

void reader::unsafeUnload(void* p, size_t sz) {
  unmapFileData(this->fdata, p, sz);
}

void reader::unsafeUnloadDArray(void* p) {
  unsigned char* pxd = reinterpret_cast<unsigned char*>(p) - sizeof(long);
  unmapFileData(this->fdata, pxd, *reinterpret_cast<long*>(pxd));
}

void reader::unsafeUnloadArray(void* p, size_t sz) {
  unmapFileData(this->fdata, p, sizeof(uint64_t) + sz * *reinterpret_cast<uint64_t*>(p));
}

// change any file ref types to point to this reader because they must be out of this file (this is a bit of a hack)
void reader::showFileSummary(std::ostream& out) const {
  out << this->fdata->path << " : " << str::showDataSize(this->fdata->file_size) << std::endl;
}

void reader::showEnvironment(std::ostream& out) const {
  str::seqs table;
  table.resize(3);

  for (const auto& b : this->sbindings) {
    std::string tn = hobbes::show(b.second.type);
    if (tn.size() > 100) { tn = tn.substr(0, 100) + "..."; }

    table[0].push_back(b.first);
    table[1].push_back("::");
    table[2].push_back(tn);
  }

  str::printHeadlessLeftAlignedTable(out, table);
}

void reader::showMappings(std::ostream& out, size_t pageRows) const {
  static const size_t bytesPerRow = 20;
  static const size_t bytesToShow = std::min<size_t>(bytesPerRow * pageRows, this->fdata->page_size);

  for (const auto& m : this->fdata->mappings) {
    out << "map from page " << m.first << " for " << m.second.pages << " page(s) at address " << reinterpret_cast<void*>(m.second.base) << std::endl;

    for (size_t i = 0; i < bytesToShow; ++i) {
      out << str::hex(*(reinterpret_cast<unsigned char*>(m.second.base) + i)) << " ";
      if (((i+1) % bytesPerRow) == 0) {
        out << std::endl;
      }
    }
    if (bytesToShow < this->fdata->page_size) {
      out << "..." << std::endl;
    }
  }
}

std::string showPageDesc(const pagedata& pd) {
  std::ostringstream ss;
  switch (pd.type()) {
  case pagetype::toc:         ss << "T"; break;
  case pagetype::environment: ss << "E"; break;
  case pagetype::data:        ss << "D"; break;
  default:                    ss << "?"; break;
  }

  std::string sz = str::from(pd.availBytes());
  for (size_t p = sz.size(); p < 5; ++p) {
    ss << "0";
  }
  ss << sz;
  return ss.str();
}

void reader::showPageTable(std::ostream& out, size_t maxRows) const {
  static const size_t cellSize = 6;
  static const size_t rowSize  = 10;

  // gather page descriptions
  str::seq pdescs;
  for (size_t i = 0; i < this->fdata->pages.size(); ++i) {
    if (i == rowSize * maxRows) {
      break;
    }
    pdescs.push_back(showPageDesc(this->fdata->pages[i]));
  }

  // show the page table
  out << "page table:" << std::endl;
  for (size_t i = 0; i < pdescs.size(); ++i) {
    out << pdescs[i] << "|";
    if (((i+1) % rowSize) == 0) {
      out << std::endl << std::string(rowSize * (cellSize + 1), '-') << std::endl;
    }
  }
  if (pdescs.size() < this->fdata->pages.size()) {
    out << "..." << std::endl;
  }
  out << std::endl;
}

void reader::show(std::ostream& out) const {
  showEnvironment(out);
}

// the interface for writing data archives
writer::writer(const std::string& path) : writer(path, WriterAccess::shared) {
}

writer::writer(const std::string& path, WriterAccess access)
  : reader(openFile(path, false, 0, HFREGION_CURRENT_FILE_FORMAT_VERSION, fregion::HFREGION_DEFAULT_MMAP_PAGE_MULTIPLE, access == WriterAccess::exclusive)) {
}

void* writer::unsafeDefine(const std::string& vn, const MonoTypePtr& ty) {
  return allocNamed(vn, ty, storageSizeOf(ty));
}

void* writer::unsafeDefineDArray(const std::string& vn, const MonoTypePtr& ty, size_t len) {
  // allocate an extra bit of space in this array data to store the actual allocated length
  size_t datasz = sizeof(long) + sizeof(long) + (len * storageSizeOf(ty));
  unsigned char* result = reinterpret_cast<unsigned char*>(allocNamed(vn, darrayty(ty), datasz));
  *reinterpret_cast<uint64_t*>(result) = datasz;
  return reinterpret_cast<void*>(result + sizeof(long));
}

void* writer::unsafeDefineArray(const std::string& vn, const MonoTypePtr& ty, size_t len) {
  size_t datasz = sizeof(long) + (len * storageSizeOf(ty));
  unsigned char* result = reinterpret_cast<unsigned char*>(allocNamed(vn, arrayty(ty), datasz));
  *reinterpret_cast<uint64_t*>(result) = len;
  return result;
}

void* writer::allocNamed(const std::string& vn, const MonoTypePtr& ty, size_t datasz) {
  // make sure that we're not redefining a value that's already defined
  if (this->fdata->bindings.find(vn) != this->fdata->bindings.end()) {
    throw std::runtime_error("Variable already defined in database: " + vn);
  }

  // allocate space for the data
  size_t dloc = findSpace(this->fdata, pagetype::data, datasz, alignment(ty));

  // add the environment binding
  bytes ety; encode(ty, &ety);
  addBinding(this->fdata, vn, ety, dloc);
  addSBinding(vn, ty, dloc);

  // get the mapped address of this data
  return mapFileData(this->fdata, dloc, datasz);
}

void* writer::unsafeStore(const MonoTypePtr& ty) {
  return allocAnon(storageSizeOf(ty), alignment(ty));
}

void* writer::unsafeStore(size_t sz, size_t align) {
  return allocAnon(sz, align);
}

uint64_t writer::unsafeStoreToOffset(size_t sz, size_t align) {
  return findSpace(this->fdata, pagetype::data, sz, align);
}

void* writer::unsafeStoreDArray(size_t esize, size_t len) {
  size_t datasz = sizeof(long) + sizeof(long) + (len * esize);
  auto* result = reinterpret_cast<unsigned char*>(allocAnon(datasz, sizeof(size_t)));
  *reinterpret_cast<long*>(result) = datasz;
  return reinterpret_cast<void*>(result + sizeof(long));
}

uint64_t writer::unsafeStoreDArrayToOffset(size_t esize, size_t len) {
  void*    p = unsafeStoreDArray(esize, len);
  uint64_t r = unsafeOffsetOfVal(true, p);

  unsafeUnloadDArray(p);
  return r;
}

void* writer::unsafeStoreArray(size_t esize, size_t len) {
  if (len > 0) {
    auto* result = reinterpret_cast<unsigned char*>(allocAnon(sizeof(long) + (len * esize), sizeof(size_t)));
    *reinterpret_cast<long*>(result) = len;
    return result;
  } else {
    return mapFileData(this->fdata, this->fdata->empty_array, sizeof(size_t));
  }
}

uint64_t writer::unsafeStoreArrayToOffset(size_t esize, size_t len) {
  void*    p = unsafeStoreArray(esize, len);
  uint64_t r = unsafeOffsetOfVal(false, p);

  unsafeUnloadArray(p, esize);
  return r;
}

void writer::signalUpdate() {
  // write a (safe) dummy byte to the file header to trigger an update signal
  seekAbs(this->fdata, 0);
  write(this->fdata, static_cast<uint8_t>(0x0d));
}

void* writer::allocAnon(size_t datasz, size_t align) {
  // allocate space for this data
  size_t dloc = findSpace(this->fdata, pagetype::data, datasz, align);

  // get the mapped address of this data
  return mapFileData(this->fdata, dloc, datasz);
}

// convenience storage methods
fileref<array<char>*> writer::store(const char* x, size_t sz) {
  return store(x, x + sz);
}

fileref<array<char>*> writer::store(const char* x) {
  return store(x, strlen(x));
}

fileref<array<char>*> writer::store(const array<char>* x) {
  return store(x->data, x->size);
}

fileref<array<char>*> writer::store(const std::string& x) {
  return store(x.begin(), x.end());
}

// create every directory in a path if it doesn't exist already
//  (equivalent to 'mkdir -p')
void ensureDirExists(const std::string& path) {
  str::seq ps = str::csplit(path, "/");
  std::ostringstream pfx;

  for (const auto& p : ps) {
    pfx << p << "/";
    if (mkdir(pfx.str().c_str(), S_IRWXU | S_IRWXG | S_IRWXO) == -1 && errno != EEXIST && errno != EISDIR) {
      throw std::runtime_error("Failed to make directory '" + pfx.str() + "' with error: " + strerror(errno));
    }
  }
}

std::string withUniqueFilenameBy(const std::string& fprefix, const std::string& fsuffix, const std::function<bool(const std::string&)>& fileOp) {
  // the directory that this file is in can be created if necessary
  ensureDirExists(str::rsplit(fprefix, "/").first);

  // keep trying for new filenames until we get one that's distinct
  size_t inst = 0;
  while (true) {
    std::ostringstream ss;
    ss << fprefix << "-" << inst << fsuffix;
    if (fileOp(ss.str())) {
      return ss.str();
    }
    ++inst;
  }
}

bool isUniqueFilename(const std::string& path, const std::string& fprefix, const std::string& fsuffix) {
  // (as withUniqueFilenameBy writes it)
  const size_t n = fprefix.size() + 1 + fsuffix.size();
  if (path.size() <= n || path.compare(0, fprefix.size(), fprefix) != 0 || path[fprefix.size()] != '-' || path.compare(path.size() - fsuffix.size(), fsuffix.size(), fsuffix) != 0) {
    return false;
  }
  for (size_t i = fprefix.size() + 1; i < path.size() - fsuffix.size(); ++i) {
    if (path[i] < '0' || path[i] > '9') {
      return false;
    }
  }
  return true;
}

// generate a new file with a given prefix & suffix
std::string uniqueFilename(const std::string& fprefix, const std::string& fsuffix) {
  return withUniqueFilenameBy(fprefix, fsuffix, [](const std::string& newpath) {
    int fd = open(newpath.c_str(), O_CREAT | O_EXCL | O_CLOEXEC, S_IRUSR | S_IWUSR | S_IRGRP | S_IWGRP | S_IROTH | S_IWOTH);
    if (fd >= 0) {
      close(fd);
      return true;
    } else if (errno == EEXIST) {
      return false;
    } else {
      throw std::runtime_error("Failed to generate a log database file with error: " + std::string(strerror(errno)));
    }
  });
}

// move an existing file to a new file with a given prefix & suffix
std::string moveToUniqueFilename(const std::string& oldpath, const std::string& fprefix, const std::string& fsuffix) {
  return withUniqueFilenameBy(fprefix, fsuffix, [&oldpath](const std::string& newpath) {
    int rt = link(oldpath.c_str(), newpath.c_str());
    if (rt == 0) {
      unlink(oldpath.c_str());
      return true;
    } else if (errno == EEXIST) {
      return false;
    } else {
      throw std::runtime_error("Failed to move to a log database file with error: " + std::string(strerror(errno)));
    }
  });
}

// take a file for one writer, or find that another writer already has it
//  (flock rather than fcntl/lockf because the lock has to belong to the open
//   file and not to the process: a second writer opened on the file by the
//   same process must neither succeed in taking it nor, when it is closed,
//   drop the lock that the first writer holds)
bool lockForWriting(writer* f) {
  return flock(f->unsafeGetFD(), LOCK_EX | LOCK_NB) == 0;
}

}

