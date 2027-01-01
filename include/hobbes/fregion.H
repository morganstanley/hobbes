/*
 * fregion : structured data file I/O, interoperable with hobbes structured file programs
 *
 *    to write a file:
 *      writer f("/path/to/file.ext");
 *      auto& s = f.series<T>("yourTableName");
 *      s(T(...)); // write a value of type T
 *
 *    to read a file (receiving values in the order they were written):
 *      reader f("/path/to/file.ext");
 *      auto& s = f.series<T>("yourTableName");
 *      T t;
 *      while (s.next(&t)) {
 *        // do something with t
 *      }
 *
 *    to write a file series recording sequencing of other series (creating the "log" or "transactions" variant of hog):
 *      writer f("/path/to/file.ext");
 *      auto& s = f.series<T>("yourTableName");
 *      auto& r = f.series<U>("yourOtherTableName");
 *      f.recordOrdering("log", s, r); // creates a series named "log" as a variant over references to s or r
 *      // write into s and r as needed
 *
 *    to read a file series sequencing other series (matching just the series of interest, not necessary to match all series nor to match in order):
 *      reader f("/path/to/file.ext");
 *      auto& log = f.ordering("log");
 *      log.match<T>("yourTableName",      [](const T& t) { ... }); // process T values in write order
 *      log.match<U>("yourOtherTableName", [](const U& u) { ... }); // process U values in write order
 *      while (log.next());                                         // read all of them across the file
 *
 *    to signal data availability to all out of process readers waiting on data:
 *      writer f("/path/to/file.ext");
 *      // write to f as needed
 *      f.signal();
 */

#ifndef HOBBES_HFREGION_H_INCLUDED
#define HOBBES_HFREGION_H_INCLUDED

#include <string>
#include <vector>
#include <map>
#include <set>
#include <unordered_map>
#include <functional>
#include <stack>
#include <limits>
#include <stdexcept>
#include <sstream>
#include <array>
#include <type_traits>

#include <cassert>
#include <cerrno>
#include <cstring>
#include <fcntl.h>
#include <sys/file.h>
#include <sys/mman.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <unistd.h>

// filesystem waits depend on platform details
#include <sys/time.h>

#if defined(__APPLE__) && defined(__MACH__)
#include <sys/event.h>
#else
#include <sys/inotify.h>
#include <sys/epoll.h>
#endif

// types with static reflection info (for reflective structs, variants, etc)
#include "reflect.H"

namespace hobbes { namespace fregion {

// the file header
struct filehead {
  uint32_t magic;    // trivial sanity check for file-type
  uint16_t pagesize; // how large does this file assume that one memory page is?
  uint16_t version;  // a file format version number (incremented when incompatibilities are introduced)
};
#define HFREGION_CURRENT_FILE_FORMAT_VERSION static_cast<uint16_t>(2)
#define HFREGION_FILE_PREFIX_BYTES           static_cast<uint32_t>(0x10a1db0d)
#define HFREGION_MAX_PAGE_SIZE               static_cast<size_t>(1<<14)
#define HFREGION_MIN_PAGE_SIZE               static_cast<size_t>(256)

// a single system page record
//   this will be stored as two bytes, the upper 2 bits used for storing a page type and the lower 14 used for free size in that page
struct pagetype {
  enum code {
    null        = 0, // a "null" page (used to mark the end of system page data)
    toc         = 1, // a "toc" page (a page of data about other pages)
    environment = 2, // an "environment" page (describing variable bindings)
    data        = 3  // a "data" page (raw data for bound variables)
  };

  static uint8_t encode(code    x) { return static_cast<uint8_t>(x); }
  static code    decode(uint8_t x) { return static_cast<code>   (x); }
};

struct pagedata {
  uint16_t ptfd;

  pagedata(pagetype::code ty = pagetype::toc, uint16_t availSz = 0) : ptfd(encode(ty, availSz)) { }
  static uint16_t encode(pagetype::code ty, uint16_t availSz) { return ((pagetype::encode(ty) & 3) << 14) | (availSz & 0x3FFF); }
  pagetype::code type() const { return pagetype::decode(this->ptfd >> 14); }
  uint16_t availBytes() const { return this->ptfd & 0x3FFF; }
  void type(pagetype::code x) { this->ptfd = encode(x, availBytes()); }
  void availBytes(uint16_t x) { this->ptfd = encode(type(), x); }
};
using pagetable = std::vector<pagedata>;

// the index of a page of data in the underlying file
using file_pageindex_t = uint64_t;

// convenience for raising errors out of errno
inline void raiseSysError [[noreturn]] (const std::string& msg, const std::string& fname) {
  std::ostringstream ss;
  ss << fname << ": " << msg << " (" << strerror(errno) << ")" << std::flush;
  throw std::runtime_error(ss.str());
}

using bytes = std::vector<uint8_t>;

// a stored name/value binding
struct binding {
  binding(const bytes& type = bytes(), size_t offset = 0, size_t boffset = 0) : type(type), offset(offset), boffset(boffset) { }

  bytes  type;    // what type of data is stored here?
  size_t offset;  // where is it stored?
  size_t boffset; // where is this binding data stored in the file?
};

using bindingset = std::map<std::string, binding>;

// a mem-mapped file region
struct fregion {
  file_pageindex_t base_page; // the base file page for this mapping
  size_t           pages;     // the number of mapped pages
  char*            base;      // the base address of this mapped region
  size_t           used;      // the number of bytes actually used out of this mapped region (when decremented to 0 we can safely unmap)
};

// account for mappings by absolute page
using fmappings = std::map<file_pageindex_t, fregion>;

// remember which mapped sections correspond to which pages
struct falloc {
  file_pageindex_t page; // the page that this was allocated out of
  size_t           size; // the number of bytes allocated to this thing
};

using fallocs = std::map<char *, falloc>;

// fast page searches (to avoid linear searches of the entire page table)
using pageseq = std::vector<file_pageindex_t>;
using ptyorder = std::map<pagetype::code, pageseq>;

// an image file, opened either for reading or writing
struct imagefile {
  imagefile() : fd(-1) { }

  // stable open file properties
  std::string path;
  bool        readonly;
  int         fd;
  uint16_t    page_size;
  uint16_t    version;

  // mutable incremental read/write state
  size_t file_size;
  size_t head_toc_pos; // the head position for writing TOC entries
  size_t empty_array;  // empty arrays of all types can be aliased

  // the fewest number of pages to mmap at one time
  // (this prevents us from making too many tiny mmap regions and hitting the OS map limit)
  size_t mmapPageMultiple;

  // toc page -> absolute page
  pageseq tocpages;

  // system, environment, data
  pagetable  pages;
  ptyorder   freespace;
  bindingset bindings;
  fmappings  mappings;
  fallocs    allocs;

  // mappings replaced in 'mappings' by a larger one from the same page, while
  // data may still have been in use out of them (unmapped when the file is closed)
  std::vector<fregion> supersededMappings;
};

// how many bytes are remaining in the page for a given index?
inline uint16_t restInPage(const imagefile* f, size_t idx) { return f->page_size - (idx % f->page_size); }

// how many pages are covered by a sequence of bytes?
inline size_t pageCount(const imagefile* f, size_t sz) { return (sz / f->page_size) + ((sz % f->page_size) > 0 ? 1 : 0); }

// basic file I/O primitives
inline void closeFile(imagefile* f) {
  // A reader/writer owns every mapping still recorded here. Individual
  // allocations normally release mappings through unmapFileData, but closing
  // a session must also release mappings that remain live in its object graph.
  // Otherwise deleting a writer closes only the fd and leaks the VMAs.
  for (const auto& mapping : f->mappings) {
    const fregion& region = mapping.second;
    (void)munmap(region.base, region.pages * f->page_size);
  }
  for (const auto& region : f->supersededMappings) {
    (void)munmap(region.base, region.pages * f->page_size);
  }
  f->mappings.clear();
  f->supersededMappings.clear();
  f->allocs.clear();

  if (f->fd > -1) {
    // closing gives up a lock taken on this file (openFile, lockForWriting in
    // db/file.H) now that nothing above is left mapped: on Linux a mapping
    // keeps the open file, and with it the lock, after its descriptor is closed.
    // It is not given up with LOCK_UN: the lock belongs to the open file, which
    // a process forked from this one shares, so a child that closed its copy of
    // a writer would take the file away from the writer in its parent.
    close(f->fd);
  }
  delete f;
}

inline bool loadFileSize(imagefile* f) {
  struct stat sb;
  if (::fstat(f->fd, &sb) < 0) {
    return false;
  }
  f->file_size = sb.st_size;
  return true;
}

inline void seekAbs(const imagefile* f, size_t pos) {
  if (::lseek(f->fd, pos, SEEK_SET) == -1) {
    raiseSysError("Can't seek to offset=" + hobbes::string::from(pos) + " in file with size=" + hobbes::string::from(f->file_size), f->path);
  }
}

inline off_t filePosition(const imagefile* f) {
  off_t r = ::lseek(f->fd, 0, SEEK_CUR);
  if (r == static_cast<off_t>(-1)) {
    raiseSysError("Can't query position in file", f->path);
  }
  return r;
}

// grow a file by some pages, or leave it as it was and throw
inline void allocPages(imagefile* f, size_t pages) {
  off_t dsz = pages * f->page_size;
  int r = ::posix_fallocate(f->fd, f->file_size, dsz);
  if (r != 0) {
    // posix_fallocate returns its error (where the system has no such call, what stands in for it sets errno)
    const int err = (r > 0) ? r : errno;

    // some file systems keep part of an extension that failed
    // give it back: nothing describes those bytes, and a writer that opened
    // the file later would count them as pages that the page table has
    // (only if the file's size is one that this extension could have left it
    //  with: any other is somebody else's doing, and not ours to undo)
    struct stat sb;
    if (::fstat(f->fd, &sb) == 0 &&
        sb.st_size > static_cast<off_t>(f->file_size) &&
        sb.st_size <= static_cast<off_t>(f->file_size) + dsz) {
      if (::ftruncate(f->fd, f->file_size) != 0) {
        // nothing more to do about it here, the failure to grow is what gets reported
      }
    }

    errno = err;
    if (err == ENOSPC) {
      raiseSysError("Can't resize file, no space available", f->path);
    } else {
      raiseSysError("Can't resize file", f->path);
    }
  }
  f->file_size += dsz;
}

inline void allocPage(imagefile* f) {
  allocPages(f, 1);
}

// trivial read and write to files, assuming type T is POD
inline void fdwrite(imagefile* f, const char* x, size_t len) {
  size_t i = 0;
  while (i < len) {
    ssize_t di = write(f->fd, x + i, len - i);

    if (di < 0) {
      if (errno != EINTR) {
        raiseSysError("Failed to write " + hobbes::string::from(len) + " bytes to file", f->path);
      }
    } else if (di == 0) {
      raiseSysError("Empty write error", f->path);
    } else {
      i += di;
    }
  }
}
template <typename T>
  inline void write(imagefile* f, const T& x) {
    fdwrite(f, reinterpret_cast<const char*>(&x), sizeof(T));
  }
template <typename TIter>
  inline void writes(imagefile* f, TIter begin, TIter end) {
    if (begin == end) {
      return;
    }
    fdwrite(f, reinterpret_cast<const char*>(&(*begin)), (end - begin) * sizeof(*begin));
  }
inline void write(imagefile* f, const std::string& x) {
  write(f, x.size());
  writes(f, x.data(), x.data() + x.size());
}
inline void write(imagefile* f, const std::vector<unsigned char>& xs) {
  write(f, xs.size());
  writes(f, xs.begin(), xs.end());
}

inline void fdread(const imagefile* f, char* x, size_t len) {
  size_t i = 0;
  while (i < len) {
    ssize_t di = read(f->fd, x + i, len - i);

    if (di < 0) {
      if (errno != EINTR) {
        raiseSysError("Failed to read " + hobbes::string::from(len) + " bytes from file", f->path);
      }
    } else if (di == 0) {
      raiseSysError("Empty read error", f->path);
    } else {
      i += di;
    }
  }
}
template <typename T>
  inline void read(const imagefile* f, T* x) {
    fdread(f, reinterpret_cast<char*>(x), sizeof(T));
  }
template <typename T>
  inline void reads(const imagefile* f, size_t sz, T* x) {
    fdread(f, reinterpret_cast<char*>(x), sz * sizeof(T));
  }
// A length read out of the file image cannot describe more data than the file
// itself holds. Without this check a corrupt or crafted image drives an
// enormous allocation before the read that would fail, so validate the count
// against the file size the same way other malformed-image cases are handled.
inline void ensureLengthInFile(const imagefile* f, size_t n, size_t esz) {
  if (n == 0) {
    return;
  }
  if (esz != 0 && n > (std::numeric_limits<size_t>::max() / esz)) {
    throw std::runtime_error(
      "Not a valid structured data file: length (" + hobbes::string::from(n) + ") overflows: " + f->path);
  }
  const size_t need = n * esz;

  // Bound by the bytes actually left from the current offset rather than the
  // whole file: a length near the end can be smaller than the file and still
  // describe far more data than remains.
  size_t avail = f->file_size;
  if (f->fd >= 0) {
    const off_t cur = lseek(f->fd, 0, SEEK_CUR);
    if (cur >= 0 && static_cast<size_t>(cur) <= f->file_size) {
      avail = f->file_size - static_cast<size_t>(cur);
    }
  }

  if (need > avail) {
    throw std::runtime_error(
      "Not a valid structured data file: length (" + hobbes::string::from(need) +
      " bytes) exceeds the " + hobbes::string::from(avail) + " bytes remaining: " + f->path);
  }
}

inline void read(imagefile* f, std::string* x) {
  size_t sz = 0;
  read(f, &sz);

  ensureLengthInFile(f, sz, sizeof(char));
  x->resize(sz);
  if (sz > 0) {
    reads(f, sz, &((*x)[0]));
  }
}
inline void read(imagefile* f, std::vector<unsigned char>* xs) {
  size_t sz = 0;
  read(f, &sz);

  ensureLengthInFile(f, sz, sizeof(unsigned char));
  xs->resize(sz);
  if (sz > 0) {
    reads(f, sz, &((*xs)[0]));
  }
}

// the absolute position of an indexed page
inline size_t pageOffset(const imagefile* f, file_pageindex_t page) { return f->page_size * page; }

// the page index implied by an absolute position
inline file_pageindex_t pageIndex(const imagefile* f, uint64_t fpos) { return fpos / f->page_size; }

// A page index derived from a file position is only meaningful if the page
// table actually describes that page. Reading a record can leave the cursor
// anywhere when the image is malformed, so the index has to be checked before
// it is used to look up page metadata.
inline void ensurePageInTable(const imagefile* f, file_pageindex_t page) {
  // widen the table size to the index type rather than narrowing the index:
  // file_pageindex_t is 64 bits, so where size_t is narrower the cast would
  // truncate and a large index could wrap into range and pass this check
  if (page >= static_cast<file_pageindex_t>(f->pages.size())) {
    throw std::runtime_error(
      "Not a valid structured data file: page index (" + hobbes::string::from(page) +
      ") is outside the page table of " + hobbes::string::from(f->pages.size()) +
      " page(s): " + f->path);
  }
}

// an absolute file position from a page and relative position
inline size_t position(const imagefile* f, file_pageindex_t page, uint16_t offset) { return pageOffset(f, page) + static_cast<uint64_t>(offset); }

// the file page for a given TOC page
inline file_pageindex_t tocPageToFilePage(const imagefile* f, uint64_t tpage) {
  if (tpage >= f->tocpages.size()) {
    throw std::runtime_error(
      "Not a valid structured data file: page table page (" + hobbes::string::from(tpage) +
      ") is outside the " + hobbes::string::from(f->tocpages.size()) +
      " page(s) of the page table: " + f->path);
  }
  return f->tocpages[tpage];
}

// the absolute position for some TOC data
inline uint64_t tocPosToFilePos(const imagefile* f, uint64_t spos) {
  uint64_t page   = spos / f->page_size;
  uint64_t offset = spos % f->page_size;

  return (tocPageToFilePage(f, page) * f->page_size) + offset;
}

// the absolute file position of a page's entry in the page table
inline size_t pageTOCPosition(const imagefile* f, file_pageindex_t page) {
  // this is how many page entries fit in the first TOC page (which includes the file header)
  const uint64_t firstTPCount = (f->page_size - sizeof(filehead) - sizeof(file_pageindex_t)) / sizeof(pagedata);

  // is the given page in the first TOC page?
  if (page < firstTPCount) {
    // if so, its TOC entry offset is just straight past the header
    return sizeof(filehead) + (page * sizeof(pagedata));
  } else {
    // ok, let's forget about the TOC entries from the first page
    page -= firstTPCount;

    // this is how many page entries fit in every subsequent TOC page
    const uint64_t restTPCount = (f->page_size - sizeof(file_pageindex_t)) / sizeof(pagedata);

    // from this we can find the TOC page that we belong on and the offset within that page
    const uint64_t tpage  = (page / restTPCount) + 1; // +1 because we've covered the first page already
    const uint64_t offset = (page % restTPCount) * sizeof(pagedata);

    // and that's all we need for the file position of this TOC entry
    return (tocPageToFilePage(f, tpage) * f->page_size) + offset;
  }
}

// rearrange our free list to accomodate this page resize
inline void updatePageSizeIndex(imagefile* f, file_pageindex_t page) {
  const pagedata& pd = f->pages[page];
  pageseq& pord = f->freespace[pd.type()];

  for (size_t k = 0; k < pord.size(); ++k) {
    if (pord[k] == page) {
      for (size_t i = k; i < pord.size() - 1; ++i) {
        if (f->pages[pord[i]].availBytes() < f->pages[pord[i+1]].availBytes()) {
          std::swap(pord[i], pord[i+1]);
        } else {
          break;
        }
      }
      break;
    }
  }
}

// insert this page (assumed new) into our size-index
//  (if it's too small to bother with, don't bother remembering it)
inline void insertPageSizeIndex(imagefile* f, file_pageindex_t page) {
  static const size_t minPageSize   = 30;
  static const size_t maxPageMemory = 200;

  const pagedata& pd = f->pages[page];
  if (pd.availBytes() < minPageSize) return;

  // figure out where to put this page
  pageseq& pord = f->freespace[pd.type()];
  size_t k = pord.size();

  for (size_t i = 0; i < pord.size(); ++i) {
    if (pd.availBytes() > f->pages[i].availBytes()) {
      k = i;
      break;
    }
  }

  pord.insert(pord.begin() + k, page);
  if (pord.size() > maxPageMemory) { pord.resize(maxPageMemory); }
}

// align a value to a boundary
template <typename T>
  inline T align(T x, T m) {
    if (m == 0 || (x % m) == 0) {
      return x;
    } else {
      return (1 + (x / m)) * m;
    }
  }

// try to find a page with as much free space as requested
inline bool findPageWithSpace(imagefile* f, pagetype::code pt, size_t datalen, size_t alignment, file_pageindex_t* idx) {
  const pageseq& pord = f->freespace[pt];
  if (pord.empty()) {
    return false;
  }

  const auto& pd  = f->pages[pord[0]];

  if (align<size_t>(f->page_size - pd.availBytes(), alignment) + datalen > f->page_size) {
    return false;
  } else {
    *idx = pord[0];
    return true;
  }
}

// update the TOC entry for a given page
inline void updateTOCData(imagefile* f, file_pageindex_t page, const pagedata& pd) {
  // pages never suddenly get free space
  pagedata& opd = f->pages[page];
  assert(pd.availBytes() <= opd.availBytes());

  // update the page table data in memory and on disk
  opd = pd;
  seekAbs(f, pageTOCPosition(f, page));
  write(f, pd);

  // re-evaluate where this page belongs in the ordering of pages with free space
  updatePageSizeIndex(f, page);
}

// how many pages will the TOC add to itself to describe this many new pages?
//
// The TOC starts a new page as soon as it fills the one that it's writing
// (even if it has nothing more to write just then), and each page that it
// starts needs an entry of its own, which can fill a page in turn.  A caller
// that is about to grow the file counts those pages here so that it can ask
// for them together with its own: if the file can't grow by all of them, then
// it doesn't grow at all and nothing has been recorded about pages it lacks.
inline size_t newTOCPageCount(const imagefile* f, size_t newpages) {
  // the entries left in the TOC page being written, and the entries in each TOC page started after it
  //  (the last bit of a TOC page links to the next one)
  const size_t headSlots = (static_cast<size_t>(restInPage(f, f->head_toc_pos)) - sizeof(file_pageindex_t)) / sizeof(pagedata);
  const size_t pageSlots = (static_cast<size_t>(f->page_size) - sizeof(file_pageindex_t)) / sizeof(pagedata);

  size_t tocpages = 0;
  while (true) {
    const size_t slots = newpages + tocpages;
    const size_t fills = (slots < headSlots) ? 0 : (1 + ((slots - headSlots) / pageSlots));

    if (fills == tocpages) {
      return tocpages;
    }
    tocpages = fills;
  }
}

// append a sequence of TOC entries (representing allocated pages)
//  (the pages that the TOC adds to itself while it writes these entries are
//   taken in order from 'tocpos', where the caller must already have allocated
//   as many as 'newTOCPageCount' says -- nothing is allocated here, because by
//   now the new pages are recorded and a failure would leave them half-described)
inline void appendTOCData(imagefile* f, const pagetable& newpages, size_t tocpos) {
  // add these new pages to the TOC
  for (const auto& newpage : newpages) {
    f->pages.push_back(newpage);

    // maintain an index of pages by size
    insertPageSizeIndex(f, f->pages.size() - 1);

    // keep track of where system pages are
    if (newpage.type() == pagetype::toc) {
      f->tocpages.push_back(f->pages.size() - 1);
    }
  }

  // we may start new TOC entry pages as we go about writing these entries
  pagetable newtocpages;

  // now let's write the new pages to the TOC, starting new pages for the TOC as necessary
  size_t idx = 0;
  while (idx < newpages.size()) {
    // the write position within this page
    uint16_t relpos = f->head_toc_pos % f->page_size;

    // the number of bytes available to write in this page
    //  (account for the last bit of the page used to link to the next system page)
    size_t bytes_avail = (f->page_size - relpos) - sizeof(file_pageindex_t);

    // the number of pagedata slots available to write in this page
    size_t slots_avail = bytes_avail / sizeof(pagedata);

    // the number of pagedata slots that we have left to write
    size_t slots_left = newpages.size() - idx;

    // the number of pagedata slots that we will fill on this cycle
    size_t slots_write = std::min(slots_avail, slots_left);

    // move to this page offset, and write all of the pagedata entries that we can
    seekAbs(f, f->head_toc_pos);
    writes(f, newpages.begin() + idx, newpages.begin() + idx + slots_write);

    // advance our read heads as far as we've just written
    idx += slots_write;
    f->head_toc_pos += slots_write * sizeof(pagedata);

    // have we written up to the link section of the page?
    // if so, we need to make a new system page and link to it
    file_pageindex_t nextpage = -1;

    if (restInPage(f, f->head_toc_pos) == sizeof(file_pageindex_t)) {
      // start a new TOC page (out of those allocated for this) and move the TOC write head to it
      assert(tocpos + f->page_size <= f->file_size);
      f->head_toc_pos = tocpos;
      tocpos += f->page_size;
      newtocpages.push_back(pagedata(pagetype::toc, 0));

      // link this finished TOC page to the new TOC page
      nextpage = f->pages.size() + newtocpages.size() - 1;
      write(f, nextpage);
    }
  }

  // if we added TOC pages while writing the input TOC entries, then TOC entries for those TOC pages need to be added too
  if (!newtocpages.empty()) {
    appendTOCData(f, newtocpages, tocpos);
  }
}

// find a location within pages of a given type where we can put a value with this length/alignment
// (if no such space can be found, allocate new page(s) as necessary)
inline size_t findSpace(imagefile* f, pagetype::code pt, size_t datalen, size_t alignment) {
  assert(datalen > 0 && alignment > 0);

  // can we find an existing page with the space that we need?
  file_pageindex_t fpage = -1;
  if (findPageWithSpace(f, pt, datalen, alignment, &fpage)) {
    pagedata& pd = f->pages[fpage];

    auto offset = align<size_t>(f->page_size - pd.availBytes(), alignment);

    updateTOCData(f, fpage, pagedata(pt, f->page_size - (offset+datalen)));
    return position(f, fpage, offset);
  }

  // if we got here, then we need to allocate one or more contiguous pages for this data
  // all allocated pages will have 0 free size, except the last one which will leave the remainder
  size_t    pages = pageCount(f, datalen);
  size_t    result = f->file_size;
  pagetable tocdata;

  // every intermediate page in this allocation will be fully exhausted
  for (size_t p = 1; p < pages; ++p) {
    tocdata.push_back(pagedata(pt, 0));
  }

  // the last page of the allocation is only fully exhausted if an exact multiple of the page size has been allocated
  // otherwise claim only the remainder as allocated
  uint64_t lpallocd = datalen % f->page_size;

  if (lpallocd == 0) {
    tocdata.push_back(pagedata(pt, 0));
  } else {
    tocdata.push_back(pagedata(pt, f->page_size - lpallocd));
  }

  // the TOC may need pages of its own to keep track of these pages
  // get all of them at once: if there's no space for some of them, then this
  // throws before anything has changed and the file stays as usable as it was
  // (taking the TOC's pages later, one at a time, left the data pages recorded
  // in memory but not in the file when the TOC couldn't get one)
  const size_t tocpages = newTOCPageCount(f, tocdata.size());
  allocPages(f, pages + tocpages);

  // keep track of these pages that we've added
  //  (the TOC's own pages follow the data, as they did when they were allocated on demand)
  appendTOCData(f, tocdata, result + (pages * f->page_size));

  return result;
}

// add a variable binding (name, type, size, and file location)
inline void addBinding(imagefile* f, const std::string& vname, const bytes& type, size_t offset) {
  // determine how much space we'll need to store it
  size_t bsz = sizeof(size_t)                // the stored data offset
             + sizeof(size_t) + vname.size() // the variable name
             + sizeof(size_t) + type.size()  // the variable's type
             ;

  // find the best place to put this data
  size_t boffset = findSpace(f, pagetype::environment, bsz, 1);

  // now just write the data there
  seekAbs(f, boffset);
  write(f, offset);
  write(f, vname);
  write(f, type);

  // oh and we'll want to keep track of it too
  f->bindings[vname] = binding(type, offset, boffset);
}

// mmap a region out of this file
inline fregion& createFileRegionMap(imagefile* f, file_pageindex_t page, size_t pages) {
  // leave no gaps in page mappings
  if (!f->mappings.empty()) {
    fregion& mr = f->mappings.rbegin()->second;

    size_t pend = mr.base_page + mr.pages;
    if (pend < page) {
      pages += (page - pend);
      page   = pend;
    }
  }

  // adjust our map page count to match the set increment
  pages = align<size_t>(pages, f->mmapPageMultiple);

  // map the specified file region into memory
  char* d = reinterpret_cast<char*>(mmap(nullptr, pages * f->page_size, PROT_READ | (f->readonly ? 0 : PROT_WRITE), MAP_SHARED, f->fd, page * f->page_size));
  if (d == MAP_FAILED) {
    raiseSysError
    (
      "Failed to map " + hobbes::string::from(pages) +
      " pages from page " + hobbes::string::from(page) +
      " out of " + hobbes::string::from(f->file_size) +
      " bytes with a page size of " + hobbes::string::from(f->page_size) +
      " bytes",
      f->path
    );
  }

  // a mapping from this page may be there already, too small for what is
  // wanted now. Whatever was handed out of it is still in use, so it can't be
  // unmapped here, and it must not be forgotten either: closeFile has to unmap
  // every mapping made of the file (on Linux a mapping left behind keeps the
  // file open, and with it a lock taken on the file, after it is closed).
  // What is in use out of it is counted against the mapping that takes its
  // place, as unmapFileData will look for it there, so that giving it back
  // doesn't release the new mapping under data handed out of that one.
  size_t used = 0;
  auto   old  = f->mappings.find(page);
  if (old != f->mappings.end()) {
    try {
      f->supersededMappings.push_back(old->second);
    } catch (...) {
      munmap(d, pages * f->page_size);
      throw;
    }
    used = old->second.used;
  }

  fregion& r = f->mappings[page];
  r.base_page = page;
  r.pages     = pages;
  r.base      = d;
  r.used      = used;
  return r;
}

// munmap a region out of this file
inline void releaseFileRegionMap(imagefile* f, const fregion& fr) {
  if (munmap(fr.base, fr.pages * f->page_size) != 0) {
    raiseSysError("Failed to unmap page " + hobbes::string::from(fr.base_page) + " from file", f->path);
  }
}

// the greatest map position <= a point
template <typename K, typename V>
  inline typename std::map<K, V>::iterator gleb(std::map<K, V>& m, const K& x) {
    auto r = m.lower_bound(x);

    if (r == m.end()) {
      if (m.size() > 0) {
        --r;
      }
    } else if (r->first != x) {
      --r;
    }
    return r;
  }

// find the mapping data for a region, or create it if necessary
inline fregion& mappedFileRegion(imagefile* f, file_pageindex_t page, size_t pages) {
  // try to find the nearest possible mapping for this page
  auto fm = gleb(f->mappings, page);

  // if we couldn't find a mapping, then we have to make one
  if (fm == f->mappings.end()) {
    return createFileRegionMap(f, page, pages);
  }
  fregion& r = fm->second;

  // if we found a mapping, and the requested region is in it, ship it!
  if (page >= r.base_page && (page + pages) <= (r.base_page + r.pages)) {
    return r;
  }

  // otherwise, we just need to make a new one
  return createFileRegionMap(f, page, pages);
}

// allocate a region of this file as mapped memory
// map data that the file is supposed to contain
//
// mapFileData maps whatever it is asked for, in multiples of mmapPageMultiple
// pages, so an offset past the end of the file usually lands inside a mapping
// anyway and faults only when it is touched. Every offset and length a reader
// takes *from the file* has to be checked against the file's size before it
// is used, or a corrupt or crafted image decides what the reader reads: the
// arithmetic here is written so that neither the sum nor a product computed
// by a caller can wrap past the check.
inline void ensureDataInFile(imagefile* f, size_t fpos, size_t sz, const char* what) {
  if (fpos <= f->file_size && sz <= f->file_size - fpos) {
    return;
  }

  // a reader's idea of the file's size goes stale as soon as a writer extends
  // the file, and a reader is expected to follow a writer that is still
  // appending, so what is out of range here may simply be new. Ask the
  // filesystem before refusing: only data that is outside the file *now* is
  // data the file does not have.
  if (loadFileSize(f) && fpos <= f->file_size && sz <= f->file_size - fpos) {
    return;
  }

  throw std::runtime_error(
    std::string(what) + " at offset " + hobbes::string::from(fpos) +
    " runs past the end of a " + hobbes::string::from(f->file_size) +
    " byte file (" + hobbes::string::from(sz) + " bytes)"
  );
}

inline char* mapFileData(imagefile* f, size_t fpos, size_t sz) {
  file_pageindex_t pagei  = fpos        / f->page_size;
  file_pageindex_t pagef  = (fpos + sz) / f->page_size;
  
  assert(pagef >= pagei);

  // get the mapped region where this data lives
  // and increment its use count
  fregion& r = mappedFileRegion(f, pagei, 1 + pagef - pagei);
  r.used += sz;

  // the result will be offset from the base of the mapped page
  // (plus any intervening pages from the base of the mapping to the page for this data)
  char* result = r.base + (f->page_size * (pagei - r.base_page)) + (fpos % f->page_size);

  // remember where this allocated data came from (in case we want to release it later)
  falloc& fa = f->allocs[result];
  fa.page = r.base_page;
  fa.size = sz;

  return result;
}

inline char* mapFileDataInFile(imagefile* f, size_t fpos, size_t sz, const char* what) {
  ensureDataInFile(f, fpos, sz, what);
  return mapFileData(f, fpos, sz);
}

// bound an element count read out of the file before it is multiplied by an
// element size: 'n * esz' is what decides how much is mapped and copied, and
// a count near 2^64 wraps that product to something small that passes any
// check made after the multiplication
//
// elements of no size put no data behind their count to hold it to, but the
// count is still the trip count of every loop over the sequence, and what the
// elements are comes out of the file as well. A reader holds such a count to
// the size of the whole file (the count's own bytes may be the last in it),
// so that no sequence has more elements than its file has bytes. A file open
// for writing is left alone: an array stored into it is allocated at its full
// length and loaded back to be filled, whatever size the file then has.
inline void ensureCountInFile(imagefile* f, size_t dataPos, size_t esz, size_t n, const char* what) {
  if (esz == 0 && !f->readonly) {
    return;
  }
  size_t from = (esz == 0) ? 0 : dataPos;
  size_t each = (esz == 0) ? 1 : esz;

  if (from <= f->file_size && n <= (f->file_size - from) / each) {
    return;
  }
  // as in ensureDataInFile: the cached size goes stale under a writer that is
  // still appending, so confirm against the file before refusing
  if (loadFileSize(f) && from <= f->file_size && n <= (f->file_size - from) / each) {
    return;
  }

  throw std::runtime_error(
    std::string(what) + " at offset " + hobbes::string::from(dataPos) +
    " claims " + hobbes::string::from(n) +
    " elements of " + hobbes::string::from(esz) +
    " bytes, past the end of a " + hobbes::string::from(f->file_size) + " byte file"
  );
}

// bound a walk along links read out of the file (the nodes of a series, the
// segments of a compressed batch): a link is a stored offset like any other,
// so a node that links back to one already visited is a list with no end. A
// file cannot hold more distinct nodes of 'nodeSize' bytes than its size
// allows, so a walk that has taken more steps than that is going in a circle.
inline void ensureLinksEndInFile(imagefile* f, size_t steps, size_t nodeSize, const char* what) {
  if (steps <= 1 + (f->file_size / nodeSize)) {
    return;
  }
  // as in ensureDataInFile: the cached size goes stale under a writer that is
  // still appending, so confirm against the file before refusing
  if (loadFileSize(f) && steps <= 1 + (f->file_size / nodeSize)) {
    return;
  }

  throw std::runtime_error(std::string(what) + " links form a cycle");
}

// deallocate memory mapped out of this file
// (if this means that there are no outstanding references to the mapping, then the mapping itself is released)
inline void unmapFileData(imagefile* f, const void* p, size_t sz) {
  auto fa = f->allocs.find(const_cast<char*>(reinterpret_cast<const char*>(p)));
  if (fa == f->allocs.end()) {
    return;
  }

  // never release more than mapFileData counted for this allocation: callers
  // often work 'sz' out again from a length stored in the file, which need not
  // be the length that was mapped (the shared empty array is mapped as just
  // its length word, and a writer can change any length while it is mapped),
  // and releasing too much drops the page mapping under everything else that
  // is still loaded from it
  if (sz > fa->second.size) {
    sz = fa->second.size;
  }

  // remember what page mapping this allocation was out of, but forget the mapping
  file_pageindex_t dpage = fa->second.page;
  f->allocs.erase(fa);

  // dereference these bytes from the page mapping
  // if the page mapping has no references, we can remove the page mapping too
  auto fm = f->mappings.find(dpage);
  if (fm == f->mappings.end()) {
    throw std::runtime_error("Internal error, inconsistent file mapping state");
  }

  if (fm->second.used > sz) {
    fm->second.used -= sz;
  } else {
    releaseFileRegionMap(f, fm->second);
    f->mappings.erase(fm);
  }
}

// map a stored sequence: a count, and 'esz' bytes of element data behind it
//
// the count comes out of the file, and 'count * esz' decides how much is
// mapped and then copied out, so a count near 2^64 wraps that product to
// something small while the count itself stays huge -- the copy then runs off
// the end of the mapping -- and 'dloc + sizeof(size_t) + count' can wrap past
// the file as well. Bound the count by what the file could hold before it is
// multiplied by anything.
inline uint8_t* mapStoredSeq(imagefile* f, size_t dloc, size_t esz, size_t* count, const char* what) {
  auto* c = reinterpret_cast<size_t*>(mapFileDataInFile(f, dloc, sizeof(size_t), what));
  size_t n = *c;
  unmapFileData(f, c, sizeof(size_t));

  ensureCountInFile(f, dloc + sizeof(size_t), esz, n, what);

  *count = n;
  return reinterpret_cast<uint8_t*>(mapFileDataInFile(f, dloc + sizeof(size_t), n * esz, what));
}

// map a stored array: a count and 'esz' bytes of element data behind it, as
// one block that starts at the count (mapStoredSeq maps the elements alone)
//
// the count is bounded the same way, before it is multiplied by anything, and
// it is unmapped before the block is mapped: the two start at the same
// address, so unmapping the count afterwards forgets the block instead.
inline char* mapStoredArray(imagefile* f, size_t dloc, size_t esz, const char* what) {
  auto* c = reinterpret_cast<size_t*>(mapFileDataInFile(f, dloc, sizeof(size_t), what));
  size_t n = *c;
  unmapFileData(f, c, sizeof(size_t));

  ensureCountInFile(f, dloc + sizeof(size_t), esz, n, what);

  return mapFileDataInFile(f, dloc, sizeof(size_t) + n * esz, what);
}

// we shouldn't ever work with files that have invalid page sizes
inline uint16_t assertValidPageSize(const imagefile* f, size_t psize) {
  if (psize < HFREGION_MIN_PAGE_SIZE) {
    throw std::runtime_error(f->path + ": System page size too small for db support (" + hobbes::string::from(psize) + ")");
  } else if (psize > HFREGION_MAX_PAGE_SIZE) {
    throw std::runtime_error(f->path + ": System page size too large for db support (" + hobbes::string::from(psize) + ")");
  } else if ((psize % sizeof(pagedata)) != 0) {
    throw std::runtime_error(f->path + ": System page size must be a multiple of " + hobbes::string::from(sizeof(pagedata)) + " (" + hobbes::string::from(psize) + ")");
  } else if ((sizeof(filehead) % sizeof(pagedata)) != 0) {
    // should be a static assert :T
    throw std::runtime_error("No page size is valid, file format internally inconsistent");
  }
  return static_cast<uint16_t>(psize);
}

// put a new file into a valid empty state
inline void createFile(imagefile* f) {
  if (f->readonly) {
    throw std::runtime_error("Can't initialize empty file for read: " + f->path);
  }
  f->page_size = assertValidPageSize(f, sysconf(_SC_PAGESIZE));
  f->version   = HFREGION_CURRENT_FILE_FORMAT_VERSION;

  // start the first page!
  allocPage(f);
  seekAbs(f, 0);

  // the first page of the file begins with a standard header
  filehead fh;
  memset(&fh, 0, sizeof(fh));
  fh.magic    = HFREGION_FILE_PREFIX_BYTES;
  fh.pagesize = f->page_size;
  fh.version  = f->version;
  write(f, fh);

  // now begin the page table, starting with a description of this page
  f->pages.push_back(pagedata(pagetype::toc, 0));
  write(f, f->pages.back());
  f->tocpages.push_back(0);

  // and point the TOC head here
  f->head_toc_pos = sizeof(filehead) + sizeof(pagedata);
}

// The page table is a chain of TOC pages, each ending with the index of the
// next one. That link is read out of the image, so a corrupt or crafted file
// can point it at a page the file does not have, or back at a page the chain
// has already read. The read loop below only ends when it finds a null page
// entry, so a link that closes a cycle never ends it: the same pages are read
// forever while the page table grows without bound, which surfaces as a hang
// rather than as the malformed image it is. Requiring each link to name a page
// that lies wholly within the file and that this chain has not read yet bounds
// the chain by the number of pages in the file.
inline void ensureTOCPageLink(const imagefile* f, file_pageindex_t page, const std::set<file_pageindex_t>& readPages) {
  const uint64_t pagesInFile = f->file_size / f->page_size;

  if (page >= pagesInFile) {
    throw std::runtime_error(
      "Not a valid structured data file: page table continues on page (" + hobbes::string::from(page) +
      ") beyond the " + hobbes::string::from(pagesInFile) + " page(s) in the file: " + f->path);
  } else if (readPages.find(page) != readPages.end()) {
    throw std::runtime_error(
      "Not a valid structured data file: page table returns to page (" + hobbes::string::from(page) +
      "), which it has already read: " + f->path);
  }
}

// read all of the page data entries possible from the current file position
inline void readPageData(imagefile* f) {
  // the TOC pages read so far, seeded with the page the caller started on
  std::set<file_pageindex_t> readpages(f->tocpages.begin(), f->tocpages.end());

  // we stop reading page data when we hit the 0 page
  // and if we get to the end of a page, there's a link to the next page
  while (true) {
    pagedata pd;
    read(f, &pd);
    if (pd.type() == pagetype::null) {
      break;
    }
    f->pages.push_back(pd);
    f->head_toc_pos += sizeof(pagedata);

    if (restInPage(f, f->head_toc_pos) == sizeof(file_pageindex_t)) {
      file_pageindex_t nextpage = -1;
      read(f, &nextpage);
      ensureTOCPageLink(f, nextpage, readpages);
      readpages.insert(nextpage);
      f->head_toc_pos = pageOffset(f, nextpage);
      f->tocpages.push_back(nextpage);
      seekAbs(f, f->head_toc_pos);
    }
  }
}

// read a single environment variable definition
inline void readEnvironmentRecord(imagefile* f) {
  size_t      offset;
  std::string vname;
  bytes       type;
  size_t      boffset = filePosition(f);

  read(f, &offset);
  read(f, &vname);
  read(f, &type);

  f->bindings[vname] = binding(type, offset, boffset);
}

// read environment data starting at some page
// (return the number of pages read to avoid erroneously double-reading environment data that might span multiple pages)
inline size_t readEnvironmentPage(imagefile* f, file_pageindex_t p) {
  // remember the offset where we began reading environment data
  size_t initOffset = pageOffset(f, p);

  // go there
  seekAbs(f, initOffset);

  // we're done when we've read as much data as is reported for whatever page we're in
  while (true) {
    // we expect to read at least one environment binding
    readEnvironmentRecord(f);
 
    // exit when we've read to the end of whatever page we're in
    //  NOTE: we have to adjust -/+ 1 byte to account for the case when an environment
    //        page is filled up to and including the last byte (otherwise we'd mistakenly
    //        assume that we have to continue reading from the next page)
    size_t           pos   = filePosition(f) - 1;
    auto tpage = file_pageindex_t(pos / f->page_size);
    uint16_t         rpos  = (pos % f->page_size) + 1;

    // a crafted image can make the record above run past the end of the page
    // table, and this loop only terminates by consulting that page's metadata
    ensurePageInTable(f, tpage);

    if (rpos == (f->page_size - f->pages[tpage].availBytes())) {
      break;
    }
  }

  // now just report on the number of pages we've read
  return pageCount(f, filePosition(f) - initOffset);
}

// read the file
inline void readFile(imagefile* f, uint16_t minVersion, uint16_t maxVersion) {
  // start reading the first page
  seekAbs(f, 0);

  // get the header, make sure it's sound
  filehead fh;
  read(f, &fh);

  if (fh.magic != HFREGION_FILE_PREFIX_BYTES) {
    throw std::runtime_error("Not a valid structured data file: " + f->path);
  } else if (fh.version < minVersion || fh.version > maxVersion) {
    if (minVersion == maxVersion) {
      throw std::runtime_error("Cannot read file format version=" + hobbes::string::from(fh.version) + " (expected version=" + hobbes::string::from(maxVersion) + ")");
    } else {
      throw std::runtime_error("Cannot read file format version=" + hobbes::string::from(fh.version) + " (expected version in [" + hobbes::string::from(minVersion) + "," + hobbes::string::from(maxVersion) + "])");
    }
  }
  f->page_size = assertValidPageSize(f, fh.pagesize);
  f->version   = fh.version;

  // load the first page descriptor
  pagedata pd;
  read(f, &pd);
  f->pages.push_back(pd);

  f->tocpages.push_back(0);
  f->head_toc_pos = sizeof(filehead) + sizeof(pagedata);

  // now read all page descriptors
  readPageData(f);

  // and then read in the environment
  for (file_pageindex_t p = 0; p < f->pages.size(); ++p) {
    if (f->pages[p].type() == pagetype::environment) {
      // read environment data starting from this page
      // (skip any contiguous pages we might have read as part of this)
      p += readEnvironmentPage(f, p) - 1;
    }
  }
}

// unless a caller says otherwise, file data is mapped in multiples of this
// many pages (1GB of 4K pages)
constexpr size_t HFREGION_DEFAULT_MMAP_PAGE_MULTIPLE = 262144;

// open a file, or create it if necessary
//
// with 'exclusive' set, a writer takes the file with flock (as lockForWriting
// in db/file.H does) before it reads or initializes anything in it, and fails
// if another open of the file has taken it -- in another process or in this
// one. A second writer on a file keeps a page table of its own, so it stores
// over the first one's data, and two writers opening one empty file would both
// initialize it. Only openers that ask are refused: a writer opened without
// 'exclusive' still shares the file, and readers never take the lock.
//
// if the lock can't be taken for any reason other than that somebody has it
// (a file system with no flock, most likely), the file is opened unprotected,
// as every file was before, rather than refused: a caller with one writer per
// file loses nothing, where failing would stop it writing there at all. Such a
// caller can find out with lockForWriting, which fails on that file too (and
// writeFile and hog do, and warn).
//
// the file is opened close-on-exec, for reading as for writing: a program that
// this process starts (pexec, spawn) has no use for the descriptor, and one
// that inherited a writer's would hold the writer's lock for as long as it
// ran, after this process had closed the file or exited. (A process forked
// from this one and not replaced by exec does share the open file, and the
// lock with it, until both have closed it.)
//
// the lock is flock's, and belongs to the open file. Where the file system
// makes it belong to the process instead (Linux does for NFS, with fcntl
// locks), a second open by this process is not refused and closing any other
// descriptor on the file drops the lock, so none of this holds there.
inline imagefile* openFile(const std::string& fname, bool readonly, uint16_t minVersion = HFREGION_CURRENT_FILE_FORMAT_VERSION, uint16_t maxVersion = HFREGION_CURRENT_FILE_FORMAT_VERSION, size_t mmapPageMultiple = HFREGION_DEFAULT_MMAP_PAGE_MULTIPLE, bool exclusive = false) {
  auto* f        = new imagefile();
  f->path             = fname;
  f->readonly         = readonly;
  f->mmapPageMultiple = mmapPageMultiple;

  try {
    // open the file
    f->fd = open(fname.c_str(), (readonly ? O_RDONLY : (O_RDWR | O_CREAT)) | O_CLOEXEC, S_IRUSR | S_IWUSR | S_IRGRP | S_IWGRP | S_IROTH | S_IWOTH);

    if (f->fd < 0) {
      raiseSysError("Unable to open for " + std::string(readonly ? "read" : "write"), fname);
    }

    if (exclusive && !readonly) {
      int rc;
      do {
        rc = ::flock(f->fd, LOCK_EX | LOCK_NB);
      } while (rc != 0 && errno == EINTR);
      if (rc != 0 && errno == EWOULDBLOCK) {
        throw std::runtime_error(fname + ": file is open for writing by another process (or by another writer in this one)");
      }
      // any other failure: no lock to be had here, carry on without (see above)
    }

    // load the initial file size
    if (!loadFileSize(f)) {
      raiseSysError("Can't stat file", f->path);
    }

    // if we've just created this file, initialize it, else read it
    if (f->file_size == 0) {
      createFile(f);
    } else {
      readFile(f, minVersion, maxVersion);
    }

    // keep a dummy value for writing all 0-length arrays
    if (!readonly) {
      auto za = f->bindings.find(".za");
      if (za != f->bindings.end()) {
        // every empty array stored from here on is a reference to this one, so
        // it has to be what this writer would have made: a length word, inside
        // the file, that says there is nothing behind it
        size_t zaPos = za->second.offset;
        if (zaPos % sizeof(size_t) != 0) {
          throw std::runtime_error("The shared empty array of '" + fname + "' is at the unaligned offset " + hobbes::string::from(zaPos));
        }
        auto* zaLen = reinterpret_cast<size_t*>(mapFileDataInFile(f, zaPos, sizeof(size_t), "shared empty array"));
        size_t len  = *zaLen;
        unmapFileData(f, zaLen, sizeof(size_t));
        if (len != 0) {
          throw std::runtime_error("The shared empty array of '" + fname + "' claims " + hobbes::string::from(len) + " elements");
        }
        f->empty_array = zaPos;
      } else {
        f->empty_array = findSpace(f, pagetype::data, sizeof(size_t), sizeof(size_t));
        addBinding(f, ".za", bytes(), f->empty_array);
      }
    }

    // there, we've loaded this file
    return f;
  } catch (...) {
    closeFile(f);
    throw;
  }
}

// does this file even represent a structured data file?
// we'll say yes if it can be opened, it has the magic number, and its size is a multiple of its page size
inline bool isFRegion(const std::string& fname) {
  auto* f = new imagefile();
  f->path      = fname;
  f->readonly  = true;

  try {
    // open it
    f->fd = ::open(fname.c_str(), O_RDONLY | O_CLOEXEC, 0);
    if (f->fd < 0) { closeFile(f); return false; }

    // get its size
    if (!loadFileSize(f)) { closeFile(f); return false; }

    // get the header
    seekAbs(f, 0);
    filehead fh;
    read(f, &fh);

    if (fh.magic != HFREGION_FILE_PREFIX_BYTES) { closeFile(f); return false; }
    f->page_size = assertValidPageSize(f, fh.pagesize);

    bool result = (f->page_size > 0) && (f->file_size % f->page_size) == 0;
    closeFile(f);
    return result;
  } catch (...) {
    closeFile(f);
    return false;
  }
}

// create all implied directories in a path
inline void ensureDirExists(const std::string& path) {
  hobbes::string::seq ps = hobbes::string::csplit(path, "/");
  std::ostringstream pfx;

  for (const auto& p : ps) {
    pfx << p << "/";
    if (mkdir(pfx.str().c_str(), S_IRWXU | S_IRWXG | S_IRWXO) == -1 && errno != EEXIST && errno != EISDIR) {
      throw std::runtime_error("Failed to make directory '" + pfx.str() + "' with error: " + strerror(errno));
    }
  }
}

// give the first unique filename with some prefix/suffix that satisfies some condition
inline std::string withUniqueFilenameBy(const std::string& fprefix, const std::string& fsuffix, const std::function<bool(const std::string&)>& fileOp) {
  // the directory that this file is in can be created if necessary
  ensureDirExists(hobbes::string::rsplit(fprefix, "/").first);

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

// generate a new file with a given prefix & suffix
inline std::string uniqueFilename(const std::string& fprefix, const std::string& fsuffix) {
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
inline std::string moveToUniqueFilename(const std::string& oldpath, const std::string& fprefix, const std::string& fsuffix) {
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

// a file reference is an index into a file where we can find a value of type T
template <typename T>
  struct fileref {
    fileref(uint64_t index = 0) : index(index) { }
    uint64_t index;
    bool operator==(const fileref<T>& rhs) const { return this->index == rhs.index; }

    fileref<T>& operator=(const fileref<T>&) = default;

    T* load(imagefile* f) const {
      return reinterpret_cast<T*>(mapFileDataInFile(f, this->index, sizeof(T), "file reference"));
    }
  };

/***********************
 *
 * type description utilities for storage types
 *
 ***********************/
inline ty::desc storedListType(const ty::desc& t, size_t tysize) {
  return ty::recursive("x", ty::sum(ty::prim("unit"), ty::tup(0, t, align<size_t>(tysize, sizeof(size_t)), ty::fileRef(ty::var("x")))));
}

// where are the values of a 'carray' (such as a batch of a series), given their alignment?
//
// A carray is a record of a count and then the values, so they are at the first
// multiple of their alignment behind the count: 8 for most types, 16 for one with an int128.
// Whatever reads or writes one has to agree on that, compiled code included.
inline size_t carrayDataOffset(size_t valueAlignment) {
  return align<size_t>(sizeof(size_t), std::max<size_t>(1, valueAlignment));
}

inline ty::desc batchSeqType(const ty::desc& t, size_t batchSize, size_t dataOffset = sizeof(size_t)) {
  return ty::app(prim("carray", ty::fn("t", "c", ty::rec("avail", 0, ty::prim("long"), "buffer", dataOffset, ty::array(ty::var("t"), ty::var("c"))))), t, ty::nat(batchSize));
}

inline ty::desc storedSeqType(const ty::desc& t, size_t batchSize, size_t dataOffset = sizeof(size_t)) {
  // data fseq t c = (^x.(()+((carray t c)@?*x@?)))@?
  return ty::app(prim("fseq", ty::fn("t", "c", ty::fileRef(storedListType(ty::fileRef(batchSeqType(t, batchSize, dataOffset)), sizeof(size_t))))), t, ty::nat(batchSize));
}

inline ty::desc maybeStoredBatchType(const bytes& bs) {
  ty::desc dty = ty::decode(bs);

  if (dty->tid == PRIV_HPPF_TYCTOR_TAPP) {
    const auto* p = reinterpret_cast<const ty::App*>(dty.get());
    if (p->f->tid == PRIV_HPPF_TYCTOR_PRIM) {
      if (reinterpret_cast<const ty::Prim*>(p->f.get())->n == "fseq") {
        if (p->args.size() >= 2) {
          return p->args[0];
        }
      }
    }
  }
  return ty::desc();
}

inline size_t inferBatchSize(const bytes& bs) {
  ty::desc dty = ty::decode(bs);

  if (dty->tid == PRIV_HPPF_TYCTOR_TAPP) {
    const auto* p = reinterpret_cast<const ty::App*>(dty.get());
    if (p->f->tid == PRIV_HPPF_TYCTOR_PRIM) {
      if (reinterpret_cast<const ty::Prim*>(p->f.get())->n == "fseq") {
        if (p->args.size() >= 2 && p->args[1]->tid == PRIV_HPPF_TYCTOR_SIZE) {
          return reinterpret_cast<const ty::Nat*>(p->args[1].get())->x;
        }
      }
    }
  }
  throw std::runtime_error("Invalid stored sequence type, can't infer size: " + ty::show(dty));
}

// the main interface for type translation into slog data
template <typename T, typename P = void>
  struct store {
  };

template <typename ... Ts>
  struct all_memcpyable { static const bool value = true; };
template <typename T, typename ... Ts>
  struct all_memcpyable<T, Ts...> { static const bool value = store<T>::can_memcpy && all_memcpyable<Ts...>::value; };

// The byte stored for a bool can be anything a file says, whereas C++ takes a bool to be 0 or 1 and
// compiles code that depends on it (a plain if/else can become an index by the byte). A bool's value
// is the low bit of its byte, in hobbes too, so after a value is copied whole out of a file that bit
// alone is left in each bool inside of it.
// (the bools are found by how T is laid out in memory, and a T that has none costs nothing here)
template <typename T, typename P = void>
  struct storedBools {
    static const bool any = false;
    static void mask(T*) { }
  };
template <typename T>
  inline void maskStoredBools(T* xs, size_t n = 1) {
    for (size_t i = 0; storedBools<T>::any && i < n; ++i) {
      storedBools<T>::mask(xs + i);
    }
  }

template <typename ... Ts>
  struct any_storedBools { static const bool value = false; };
template <typename T, typename ... Ts>
  struct any_storedBools<T, Ts...> { static const bool value = storedBools<T>::any || any_storedBools<Ts...>::value; };

struct someStoredBools { static const bool any = true; };

template <>
  struct storedBools<bool> : public someStoredBools {
    static void mask(bool* x) { *reinterpret_cast<uint8_t*>(x) &= 1; }
  };
template <typename T, size_t N>
  struct storedBools<T[N], typename tbool<storedBools<T>::any>::type> : public someStoredBools {
    static void mask(T (*x)[N]) { maskStoredBools(*x, N); }
  };
template <typename T, size_t N>
  struct storedBools<std::array<T,N>, typename tbool<storedBools<T>::any>::type> : public someStoredBools {
    static void mask(std::array<T,N>* x) { maskStoredBools(x->data(), N); }
  };
template <typename T, size_t N>
  struct storedBools<carray<T,N>, typename tbool<storedBools<T>::any>::type> : public someStoredBools {
    static void mask(carray<T,N>* x) { maskStoredBools(x->data, N); }
  };
template <typename U, typename V>
  struct storedBools<std::pair<U,V>, typename tbool<any_storedBools<U,V>::value>::type> : public someStoredBools {
    static void mask(std::pair<U,V>* x) { maskStoredBools(&x->first); maskStoredBools(&x->second); }
  };
template <typename ... Ts>
  struct storedBools<tuple<Ts...>, typename tbool<any_storedBools<Ts...>::value>::type> : public someStoredBools {
    template <size_t ... is>
      static void maskAt(tuple<Ts...>* x, std::index_sequence<is...>) { (void)std::initializer_list<int>{(maskStoredBools(x->template atP<is>()), 0)...}; }
    static void mask(tuple<Ts...>* x) { maskAt(x, std::index_sequence_for<Ts...>()); }
  };
struct maskFieldF {
  uint8_t* x;
  size_t   maxAlign, offset; // (no field is aligned more than its struct is, which may be packed)

  template <typename T>
    void visit(const char*) {
      this->offset = align<size_t>(this->offset, std::min<size_t>(alignof(T), this->maxAlign));
      maskStoredBools(reinterpret_cast<T*>(this->x + this->offset));
      this->offset += sizeof(T);
    }
};
template <typename T>
  struct storedBools<T, typename tbool<T::is_hmeta_struct && storedBools<typename T::as_tuple_type>::any>::type> : public someStoredBools {
    static void mask(T* x) {
      maskFieldF mfF{reinterpret_cast<uint8_t*>(x), alignof(T), 0};
      T::meta(mfF);
    }
  };
template <size_t tag, typename T, typename M>
  struct variantMaskStoredBools {
    static void fn(T* vd) { maskStoredBools(vd); }
  };
template <typename ... Ts>
  struct storedBools<variant<Ts...>, typename tbool<any_storedBools<Ts...>::value>::type> : public someStoredBools {
    static void mask(variant<Ts...>* x) {
      if (x->unsafeTag() < sizeof...(Ts)) {
        x->template apply<void, variantMaskStoredBools, void>();
      }
    }
  };

template <typename T, typename R>
  struct storedBoolsAs : public someStoredBools {
    static void mask(T* x) { maskStoredBools(reinterpret_cast<R*>(x)); }
  };
template <typename T>
  struct storedBools<T, typename tbool<T::is_hmeta_enum && storedBools<typename T::rep_t>::any>::type> : public storedBoolsAs<T, typename T::rep_t> { };
template <typename T>
  struct storedBools<T, typename tbool<T::is_hmeta_variant && storedBools<typename T::as_variant_type>::any>::type> : public storedBoolsAs<T, typename T::as_variant_type> { };
template <typename T>
  struct storedBools<T, typename tbool<T::is_hmeta_alias && storedBools<typename T::type>::any>::type> : public storedBoolsAs<T, typename T::type> { };

// codecs for built-in types
#define PRIV_HFREGION_DEFINE_PRIMTYS(T, n) \
  template <> \
    struct store<T> { \
      static ty::desc    storeType()                                  { return ty::prim(n); } \
      static const bool  can_memcpy = true; \
      static size_t      size()                                       { return sizeof(T); } \
      static size_t      alignment()                                  { return sizeof(T); } \
      static void        write(imagefile*, void* p,       const T& x) { *(reinterpret_cast<T*>(p)) = x; } \
      static void        read (imagefile*, const void* p, T* x)       { *x = *(reinterpret_cast<const T*>(p)); } \
    }

PRIV_HFREGION_DEFINE_PRIMTYS(uint8_t,  "byte");
PRIV_HFREGION_DEFINE_PRIMTYS(char,     "char");
PRIV_HFREGION_DEFINE_PRIMTYS(int16_t,  "short");
PRIV_HFREGION_DEFINE_PRIMTYS(uint16_t, "short");
PRIV_HFREGION_DEFINE_PRIMTYS(int32_t,  "int");
PRIV_HFREGION_DEFINE_PRIMTYS(uint32_t, "int");
PRIV_HFREGION_DEFINE_PRIMTYS(int64_t,  "long");
PRIV_HFREGION_DEFINE_PRIMTYS(uint64_t, "long");
#if defined(__APPLE__) && defined(__MACH__)
PRIV_HFREGION_DEFINE_PRIMTYS(size_t, "long");
#endif
PRIV_HFREGION_DEFINE_PRIMTYS(__int128, "int128");
PRIV_HFREGION_DEFINE_PRIMTYS(float,    "float");
PRIV_HFREGION_DEFINE_PRIMTYS(double,   "double");

template <>
  struct store<bool> {
    static ty::desc    storeType()                                     { return ty::prim("bool"); }
    static const bool  can_memcpy = true;
    static size_t      size()                                          { return sizeof(bool); }
    static size_t      alignment()                                     { return sizeof(bool); }
    static void        write(imagefile*, void* p,       const bool& x) { *(reinterpret_cast<bool*>(p)) = x; }
    static void        read (imagefile*, const void* p, bool* x)       { *x = (*(reinterpret_cast<const uint8_t*>(p)) & 1) != 0; }
  };

// store unit
template <>
  struct store<unit> {
    static ty::desc storeType() { return ty::prim("unit"); }
    static const bool can_memcpy = false;
    static size_t size() { return 0; }
    static size_t alignment() { return 1; }
    static void write(imagefile*, void*, const unit&) { }
    static void read(imagefile*, const void*, unit*) { }
  };

// store fixed-length arrays
template <typename T, size_t N>
  struct storeFixedArrayDef {
    static ty::desc storeType() { return ty::array(store<T>::storeType(), ty::nat(N)); }

    static size_t size()      { return store<T>::size() * N; }
    static size_t alignment() { return store<T>::alignment(); }
  };

template <typename T, size_t N>
  struct store<T[N], typename tbool<store<T>::can_memcpy>::type> : public storeFixedArrayDef<T,N> {
    static const bool can_memcpy = true;
    static void write(imagefile*, void* p,       const T (&x)[N]) { memcpy(p, x, N*sizeof(T)); }
    static void read (imagefile*, const void* p, T       (*x)[N]) { memcpy(reinterpret_cast<void*>(x), p, N*sizeof(T)); maskStoredBools(x); }
  };

template <typename T, size_t N>
  struct store<T[N], typename tbool<!store<T>::can_memcpy>::type> : public storeFixedArrayDef<T,N> {
    static const bool can_memcpy = false;
    static void write(imagefile* f, void* p, const T (&x)[N]) {
      for (size_t i = 0; i < N; ++i) {
        store<T>::write(f, p, x[i]);
        p = reinterpret_cast<uint8_t*>(p) + store<T>::size();
      }
    }
    static void read (imagefile* f, const void* p, T (*x)[N]) {
      for (size_t i = 0; i < N; ++i) {
        store<T>::read(f, p, &(*x)[i]);
        p = reinterpret_cast<const uint8_t*>(p) + store<T>::size();
      }
    }
  };

template <typename T, size_t N>
  struct store<std::array<T, N>, typename tbool<store<T>::can_memcpy>::type> : public storeFixedArrayDef<T,N> {
    static const bool can_memcpy = true;
    static void write(imagefile*, void* p,       const std::array<T, N>& x) { memcpy(p, &x, N*sizeof(T)); }
    static void read (imagefile*, const void* p, std::array<T, N>*       x) { memcpy(reinterpret_cast<void*>(x),  p, N*sizeof(T)); maskStoredBools(x); }
  };

template <typename T, size_t N>
  struct store<std::array<T, N>, typename tbool<!store<T>::can_memcpy>::type> : public storeFixedArrayDef<T,N> {
    static const bool can_memcpy = false;
    static void write(imagefile* f, void* p, const std::array<T, N>& x) {
      for (size_t i = 0; i < N; ++i) {
        store<T>::write(f, p, x[i]);
        p = reinterpret_cast<uint8_t*>(p) + store<T>::size();
      }
    }
    static void read(imagefile* f, const void* p, std::array<T, N>* x) {
      for (size_t i = 0; i < N; ++i) {
        store<T>::read(f, p, &(*x)[i]);
        p = reinterpret_cast<const uint8_t*>(p) + store<T>::size();
      }
    }
  };

// store fixed-capacity variable-length arrays
template <typename T, size_t N>
  struct storeCArrayDef {
    // data carray t n = {avail:long, buffer:[:t|n:]}
    static ty::desc storeType() { return ty::app(prim("carray", ty::fn("t", "c", ty::rec("avail", 0, ty::prim("long"), "buffer", carrayDataOffset(store<T>::alignment()), ty::array(ty::var("t"), ty::var("c"))))), store<T>::storeType(), ty::nat(N)); }

    static size_t size()      { static const size_t sz=align(align(sizeof(size_t), alignment())+store<T>::size()*N, alignment()); return sz; }
    static size_t alignment() { static const size_t a =std::max<size_t>(sizeof(size_t), store<T>::alignment()); return a; }
  };

template <typename T, size_t N>
  struct store<carray<T,N>, typename tbool<store<T>::can_memcpy>::type> : public storeCArrayDef<T,N> {
    static const bool can_memcpy = true;
    static void write(imagefile*, void*       p, const carray<T,N>& x) { memcpy(p, &x, storeCArrayDef<T,N>::alignment()+sizeof(T)*x.size); }
    static void read(imagefile*,  const void* p, carray<T,N>*       x) {
      // the stored length comes from the file image and must not exceed the
      // fixed capacity N, or the copy overruns x->data[N]
      const size_t n = *reinterpret_cast<const size_t*>(p);
      if (n > N) {
        throw std::runtime_error("Not a valid structured data file: carray length (" + hobbes::string::from(n) + ") exceeds capacity (" + hobbes::string::from(N) + ")");
      }
      memcpy(reinterpret_cast<void*>(x), p, storeCArrayDef<T,N>::alignment()+sizeof(T)*n);
      maskStoredBools(x->data, n);
    }
  };

template <typename T, size_t N>
  struct store<carray<T,N>, typename tbool<!store<T>::can_memcpy>::type> : public storeCArrayDef<T,N> {
    static const bool can_memcpy = false;
    static void write(imagefile* f, void* p, const carray<T,N>& x) {
      *reinterpret_cast<size_t*>(p) = x.size;
      p = reinterpret_cast<uint8_t*>(p) + storeCArrayDef<T,N>::alignment();
      for (size_t i = 0; i < x.size; ++i) {
        store<T>::write(f, p, x.data[i]);
        p = reinterpret_cast<uint8_t*>(p) + store<T>::size();
      }
    }
    static void read(imagefile* f, const void* p, carray<T,N>* x) {
      // the stored length comes from the file image and must not exceed the
      // fixed capacity N, or the loop writes past x->data[N]
      const size_t n = *reinterpret_cast<const size_t*>(p);
      if (n > N) {
        throw std::runtime_error("Not a valid structured data file: carray length (" + hobbes::string::from(n) + ") exceeds capacity (" + hobbes::string::from(N) + ")");
      }
      x->size = n;
      p = reinterpret_cast<const uint8_t*>(p) + storeCArrayDef<T,N>::alignment();
      for (size_t i = 0; i < n; ++i) {
        store<T>::read(f, p, &x->data[i]);
        p = reinterpret_cast<const uint8_t*>(p) + store<T>::size();
      }
    }
  };

// store strings
template <>
  struct store<std::string> {
    static const bool can_memcpy = false;
    static ty::desc storeType() { return ty::fileRef(ty::array(ty::prim("char"))); }
    static size_t size() { return sizeof(size_t); }
    static size_t alignment() { return sizeof(size_t); }

    static void write(imagefile* f, void* p, const std::string& x) {
      if (!x.empty()) {
        auto bc = sizeof(size_t) + x.size();

        size_t dloc = findSpace(f, pagetype::data, bc, sizeof(size_t));
        auto* d = reinterpret_cast<uint8_t*>(mapFileData(f, dloc, bc));
        *reinterpret_cast<size_t*>(d) = x.size();
        memcpy(d+sizeof(size_t), x.data(), x.size());
        unmapFileData(f, d, bc);

        *reinterpret_cast<size_t*>(p) = dloc;
      } else {
        *reinterpret_cast<size_t*>(p) = f->empty_array;
      }
    }
    static void read (imagefile* f, const void* p, std::string* x) {
      auto     dloc = *reinterpret_cast<const size_t*>(p);
      size_t n = 0;
      char*  s = reinterpret_cast<char*>(mapStoredSeq(f, dloc, sizeof(char), &n, "stored string"));

      x->assign(s, s + n);

      unmapFileData(f, s, n);
    }
  };

// store vectors
template <typename T>
  struct storeVectorDef {
    static ty::desc storeType() { return ty::fileRef(ty::array(store<T>::storeType())); }
    static size_t size() { return sizeof(size_t); }
    static size_t alignment() { return sizeof(size_t); }
  };
template <typename T>
  struct store<std::vector<T>, typename tbool<store<T>::can_memcpy>::type> : public storeVectorDef<T> {
    static const bool can_memcpy = false;
    static void write(imagefile* f, void* p, const std::vector<T>& x) {
      if (!x.empty()) {
        auto bc = sizeof(size_t) + sizeof(T)*x.size();

        size_t dloc = findSpace(f, pagetype::data, bc, sizeof(size_t));
        auto* d = reinterpret_cast<uint8_t*>(mapFileData(f, dloc, bc));
        *reinterpret_cast<size_t*>(d) = x.size();
        memcpy(d+sizeof(size_t), &x[0], sizeof(T)*x.size());
        unmapFileData(f, d, bc);

        *reinterpret_cast<size_t*>(p) = dloc;
      } else {
        *reinterpret_cast<size_t*>(p) = f->empty_array;
      }
    }
    static void read(imagefile* f, const void* p, std::vector<T>* x) {
      auto     dloc = *reinterpret_cast<const size_t*>(p);
      size_t n = 0;
      auto* d = mapStoredSeq(f, dloc, sizeof(T), &n, "stored vector");

      x->resize(n);
      if (n > 0) {
        memcpy(reinterpret_cast<void*>(&(*x)[0]), d, n * sizeof(T));
        maskStoredBools(&(*x)[0], n);
      }

      unmapFileData(f, d, n * sizeof(T));
    }
  };
template <typename T>
  struct store<std::vector<T>, typename tbool<!store<T>::can_memcpy>::type> : public storeVectorDef<T> {
    static const bool can_memcpy = false;
    static void write(imagefile* f, void* p, const std::vector<T>& x) {
      if (!x.empty()) {
        size_t tsz = store<T>::size();
        auto   bc  = sizeof(size_t) + tsz*x.size();

        size_t dloc = findSpace(f, pagetype::data, bc, sizeof(size_t));
        auto* d = reinterpret_cast<uint8_t*>(mapFileData(f, dloc, bc));
        *reinterpret_cast<size_t*>(d) = x.size();

        auto *dc = d + sizeof(size_t);
        for (const auto& xv : x) {
          store<T>::write(f, dc, xv);
          dc += tsz;
        }
        unmapFileData(f, d, bc);

        *reinterpret_cast<size_t*>(p) = dloc;
      } else {
        *reinterpret_cast<size_t*>(p) = f->empty_array;
      }
    }
    static void read(imagefile* f, const void* p, std::vector<T>* x) {
      size_t   tsz  = store<T>::size();
      auto     dloc = *reinterpret_cast<const size_t*>(p);
      size_t n = 0;
      auto* d = mapStoredSeq(f, dloc, tsz, &n, "stored vector");
      uint8_t* dc = d;

      x->resize(n);
      for (size_t i = 0; i < n; ++i) {
        store<T>::read(f, dc, &(*x)[i]);
        dc += tsz;
      }

      unmapFileData(f, d, n * tsz);
    }
  };

// bit vectors wind up being represented differently ...
template <>
  struct store<std::vector<bool>> : public storeVectorDef<bool> {
    static const bool can_memcpy = false;
    static void write(imagefile* f, void* p, const std::vector<bool>& x) {
      if (!x.empty()) {
        auto   bc  = sizeof(size_t) + x.size();

        size_t dloc = findSpace(f, pagetype::data, bc, sizeof(size_t));
        auto* d = reinterpret_cast<uint8_t*>(mapFileData(f, dloc, bc));
        *reinterpret_cast<size_t*>(d) = x.size();

        auto *dc = d + sizeof(size_t);
        for (const auto& xv : x) {
          store<bool>::write(f, dc, xv);
          dc += 1;
        }
        unmapFileData(f, d, bc);

        *reinterpret_cast<size_t*>(p) = dloc;
      } else {
        *reinterpret_cast<size_t*>(p) = f->empty_array;
      }
    }
    static void read(imagefile* f, const void* p, std::vector<bool>* x) {
      auto     dloc = *reinterpret_cast<const size_t*>(p);
      size_t n = 0;
      auto* d = mapStoredSeq(f, dloc, sizeof(uint8_t), &n, "stored bit vector");
      uint8_t* dc = d;

      x->resize(n);
      for (size_t i = 0; i < n; ++i) {
        bool val=false;
        store<bool>::read(f, dc, &val);
        (*x)[i] = val;
        dc += 1;
      }

      unmapFileData(f, d, n);
    }
  };

// store pairs
template <typename U, typename V>
  struct storePairDef {
    static ty::desc storeType() {
      return ty::tup(0, store<U>::storeType(), align<size_t>(store<U>::size(), store<V>::alignment()), store<V>::storeType());
    }
    static size_t alignment() { return std::max<size_t>(store<U>::alignment(), store<V>::alignment()); }
    static size_t size() { auto usz = store<U>::size(); return align<size_t>(usz + (align<size_t>(usz, store<V>::alignment()) - usz) + store<V>::size(), alignment()); }
  };

template <typename U, typename V>
  struct store<std::pair<U,V>, typename tbool<all_memcpyable<U, V>::value>::type> : public storePairDef<U,V> {
    static const bool can_memcpy = true;
    static void write(imagefile*, void* p,       const std::pair<U,V>& x) { memcpy(p, &x, sizeof(x)); }
    static void read (imagefile*, const void* p, std::pair<U,V>* x)       { memcpy(reinterpret_cast<void*>(x), p, sizeof(*x)); maskStoredBools(x); }
  };
template <typename U, typename V>
  struct store<std::pair<U,V>, typename tbool<!all_memcpyable<U, V>::value>::type> : public storePairDef<U,V> {
    static const bool can_memcpy = false;
    static void write(imagefile* f, void* p, const std::pair<U,V>& x) {
      store<U>::write(f, p, x.first);
      store<V>::write(f, reinterpret_cast<uint8_t*>(p)+align<size_t>(store<U>::size(), store<V>::alignment()), x.second);
    }
    static void read (imagefile* f, const void* p, std::pair<U,V>* x) {
      store<U>::read(f, p, &x->first);
      store<V>::read(f, reinterpret_cast<const uint8_t*>(p)+align<size_t>(store<U>::size(), store<V>::alignment()), &x->second);
    }
  };

// store tuples
template <size_t i, size_t n, typename ... Ts>
  struct storeTupleDef {
    using H = typename nth<i, Ts...>::type;
    using TT = tuple<Ts...>;
    using offs = typename TT::offs;
    using Recurse = storeTupleDef<i + 1, n, Ts...>;

    static void fieldDefs(size_t offset, ty::Struct::Fields* fs) {
      offset = align(offset, store<H>::alignment());
      fs->push_back(ty::Struct::Field(".f" + hobbes::string::from(i), offset, store<H>::storeType()));
      Recurse::fieldDefs(offset + store<H>::size(), fs);
    }
    static ty::desc storeType() { ty::Struct::Fields fs; fieldDefs(0, &fs); return ty::record(fs); }

    static size_t alignment()                   { static size_t a=std::max<size_t>(store<H>::alignment(), Recurse::alignment()); return a; }
    static size_t tailOffsetFrom(size_t offset) { return Recurse::tailOffsetFrom(align(offset, store<H>::alignment()) + store<H>::size()); }
    static size_t size()                        { static size_t sz=align(tailOffsetFrom(0), alignment()); return sz; }

    static void incrWrite(imagefile* f, void* p, const tuple<Ts...>& x) {
      p = reinterpret_cast<void*>(align(reinterpret_cast<size_t>(p), store<H>::alignment()));
      store<H>::write(f, p, x.template at<i>());
      Recurse::incrWrite(f, reinterpret_cast<uint8_t*>(p) + store<H>::size(), x);
    }
    static void incrRead(imagefile* f, const void* p, tuple<Ts...>* x) {
      p = reinterpret_cast<const void*>(align(reinterpret_cast<size_t>(p), store<H>::alignment()));
      store<H>::read(f, p, &x->template at<i>());
      Recurse::incrRead(f, reinterpret_cast<const uint8_t*>(p) + store<H>::size(), x);
    }
  };
template <size_t n, typename ... Ts>
  struct storeTupleDef<n, n, Ts...> {
    static void fieldDefs(size_t, ty::Struct::Fields*) { }
    static ty::desc storeType()                 { return ty::prim("unit"); }
    static size_t alignment()                   { return  1; }
    static size_t tailOffsetFrom(size_t offset) { return offset; }
    static size_t size()                        { return  0; }

    static void incrWrite(imagefile*, void*, const tuple<Ts...>&) { }
    static void incrRead (imagefile*, const void*, tuple<Ts...>*) { }
  };

template <typename ... Ts>
  struct store<tuple<Ts...>, typename tbool<all_memcpyable<Ts...>::value>::type> : public storeTupleDef<0, sizeof...(Ts), Ts...> {
    static const bool can_memcpy = true;
    static void write(imagefile*, void* p,       const tuple<Ts...>& x) { memcpy(p, &x, sizeof( x)); }
    static void read (imagefile*, const void* p, tuple<Ts...>* x)       { memcpy(reinterpret_cast<void*>(x),  p, sizeof(*x)); maskStoredBools(x); }
  };
template <typename ... Ts>
  struct store<tuple<Ts...>, typename tbool<!all_memcpyable<Ts...>::value>::type> : public storeTupleDef<0, sizeof...(Ts), Ts...> {
    static const bool can_memcpy = false;
    using Reflect = storeTupleDef<0, sizeof...(Ts), Ts...>;

    static void write(imagefile* f, void* p, const tuple<Ts...>& x) {
      Reflect::incrWrite(f, p, x);
    }
    static void read (imagefile* f, const void* p, tuple<Ts...>* x) {
      Reflect::incrRead(f, p, x);
    }
  };

// store reflective structs
struct defStructF {
  ty::Struct::Fields* fs;
  size_t offset;
  defStructF(ty::Struct::Fields* fs) : fs(fs), offset(0) { }

  template <typename T>
    void visit(const char* fname) {
      this->offset = align<size_t>(this->offset, store<T>::alignment());
      this->fs->push_back(ty::Struct::Field(fname, this->offset, store<T>::storeType()));
      this->offset += store<T>::size();
    }
};

struct calcSizeF {
  size_t* sz;
  size_t* maxAlign;
  calcSizeF(size_t* sz, size_t* maxAlign) : sz(sz), maxAlign(maxAlign) { *this->sz = 0; }

  template <typename T>
    void visit(const char*) {
      *this->sz       = align<size_t>(*this->sz, store<T>::alignment()) + store<T>::size();
      *this->maxAlign = std::max<size_t>(*this->maxAlign, store<T>::alignment());
    }
};

template <typename T>
  struct storeStructDef {
    static ty::desc storeType() {
      ty::Struct::Fields fs;
      defStructF df(&fs);
      T::meta(df);
      return ty::record(fs);
    }

    static size_t size() {
      size_t sz       = 0;
      size_t maxAlign = 1;
      calcSizeF csF(&sz, &maxAlign);
      T::meta(csF);
      return align<size_t>(sz, maxAlign);
    }
    static size_t alignment() {
      size_t sz       = 0;
      size_t maxAlign = 1;
      calcSizeF csF(&sz, &maxAlign);
      T::meta(csF);
      return maxAlign;
    }
  };

template <typename T>
  struct store<T, typename tbool<T::is_hmeta_struct && store<typename T::as_tuple_type>::can_memcpy>::type> : public storeStructDef<T> {
    static const bool can_memcpy = true;
    static void write(imagefile*, void* p,       const T& x) { memcpy(p, &x, sizeof(T)); }
    static void read (imagefile*, const void* p, T*       x) { memcpy(reinterpret_cast<void*>(x),  p, sizeof(T)); maskStoredBools(x); }
  };

struct writeFieldF {
  imagefile*     f;
  uint8_t*       o;
  const uint8_t* i;
  size_t         ooffset, ioffset;
  writeFieldF(imagefile* f, uint8_t* o, const uint8_t* i) : f(f), o(o), i(i), ooffset(0), ioffset(0) { }

  template <typename T>
    void visit(const char*) {
      auto ooff = align<size_t>(this->ooffset, store<T>::alignment());
      auto ioff = align<size_t>(this->ioffset, alignof(T));

      store<T>::write(this->f, this->o + ooff, *reinterpret_cast<const T*>(this->i + ioff));

      this->ooffset = ooff + store<T>::size();
      this->ioffset = ioff + sizeof(T);
    }
};

struct readFieldF {
  imagefile*     f;
  const uint8_t* i;
  uint8_t*       o;
  size_t         ooffset, ioffset;
  readFieldF(imagefile* f, const uint8_t* i, uint8_t* o) : f(f), i(i), o(o), ooffset(0), ioffset(0) { }

  template <typename T>
    void visit(const char*) {
      auto ioff = align<size_t>(this->ioffset, store<T>::alignment());
      auto ooff = align<size_t>(this->ooffset, alignof(T));

      store<T>::read(this->f, this->i + ioff, reinterpret_cast<T*>(this->o + ooff));

      this->ioffset = ioff + store<T>::size();
      this->ooffset = ooff + sizeof(T);
    }
};

template <typename T>
  struct store<T, typename tbool<T::is_hmeta_struct && !store<typename T::as_tuple_type>::can_memcpy>::type> : public storeStructDef<T> {
    static const bool can_memcpy = false;
    static void write(imagefile* f, void* p, const T& x) {
      writeFieldF wfF(f, reinterpret_cast<uint8_t*>(p), reinterpret_cast<const uint8_t*>(&x));
      T::meta(wfF);
    }
    static void read (imagefile* f, const void* p, T* x) {
      readFieldF rfF(f, reinterpret_cast<const uint8_t*>(p), reinterpret_cast<uint8_t*>(x));
      T::meta(rfF);
    }
  };

// store reflective enumerations
template <typename T>
  struct store<T, typename tbool<T::is_hmeta_enum>::type> {
    static const bool can_memcpy = true;
    
    static ty::desc storeType() {
      return ty::enumdef(store<typename T::rep_t>::storeType(), T::meta());
    }

    static size_t size()      { return sizeof(typename T::rep_t); }
    static size_t alignment() { return sizeof(typename T::rep_t); }

    static void write(imagefile*, void* p,       const T& x) { memcpy(p, &x, sizeof(typename T::rep_t)); }
    static void read (imagefile*, const void* p, T*       x) { memcpy(reinterpret_cast<void*>(x),  p, sizeof(typename T::rep_t)); maskStoredBools(x); }
  };

// store variants
template <size_t i, size_t n, typename ... Ts>
  struct storeVariantDef {
    using H = typename nth<i, Ts...>::type;
    using VT = variant<Ts...>;
    using Recurse = storeVariantDef<i + 1, n, Ts...>;

    static void ctorDefs(ty::Variant::Ctors* cs) {
      cs->push_back(ty::Variant::Ctor(".f" + hobbes::string::from(i), static_cast<int>(i), store<H>::storeType()));
      Recurse::ctorDefs(cs);
    }
    static ty::desc storeType() { ty::Variant::Ctors cs; ctorDefs(&cs); return ty::variant(cs); }

    static size_t maxSize()      { return std::max<size_t>(store<H>::size(),      Recurse::maxSize());      }
    static size_t maxAlignment() { return std::max<size_t>(store<H>::alignment(), Recurse::maxAlignment()); }
    static size_t tagOffset()    { return align<size_t>(sizeof(uint32_t), maxAlignment()); }

    // (padded for the tag's alignment as well as the payloads', as the variant is in memory and as readers of
    //  the stored type expect: every check of an offset out of a file is made with this size)
    static size_t alignment() { return std::max<size_t>(sizeof(uint32_t), maxAlignment()); }
    static size_t size()      { return align<size_t>(tagOffset() + maxSize(), alignment()); }
  };
template <size_t n, typename ... Ts>
  struct storeVariantDef<n, n, Ts...> {
    static void ctorDefs(ty::Variant::Ctors*) { }
    static ty::desc storeType()   { return ty::prim("void"); }
    static size_t maxSize()       { return 0;  }
    static size_t maxAlignment()  { return 1;  }
  };

template <typename ... Ts>
  struct store<variant<Ts...>, typename tbool<all_memcpyable<Ts...>::value>::type> : public storeVariantDef<0, sizeof...(Ts), Ts...> {
    static const bool can_memcpy = true;
    static void write(imagefile*, void* p,       const variant<Ts...>& x) { memcpy(p, &x, sizeof( x)); }
    static void read (imagefile*, const void* p, variant<Ts...>* x)       { memcpy(reinterpret_cast<void*>(x),  p, sizeof(*x)); maskStoredBools(x); }
  };

template <size_t tag, typename T, typename M>
  struct variantGenWrite {
    static void fn(T* vd, imagefile* f, void* p, size_t tagOffset) {
      *reinterpret_cast<uint32_t*>(p) = tag;
      store<T>::write(f, reinterpret_cast<uint8_t*>(p) + tagOffset, *vd);
    }
  };
template <size_t tag, typename T, typename M>
  struct variantGenRead {
    static void fn(T* vd, imagefile* f, const void* p, size_t tagOffset) {
      store<T>::read(f, reinterpret_cast<const uint8_t*>(p) + tagOffset, vd);
    }
  };
template <typename ... Ts>
  struct store<variant<Ts...>, typename tbool<!all_memcpyable<Ts...>::value>::type> : public storeVariantDef<0, sizeof...(Ts), Ts...> {
    static const bool can_memcpy = false;
    using Reflect = storeVariantDef<0, sizeof...(Ts), Ts...>;

    static void write(imagefile* f, void* p, const variant<Ts...>& x) {
      x.template apply<void, variantGenWrite, void, imagefile*, void*, size_t>(f, p, Reflect::tagOffset());
    }
    static void read (imagefile* f, const void* p, variant<Ts...>* x) {
      // the tag comes from the file: it goes in the variant only with the
      // payload it names (see variant::unsafeReset)
      const uint32_t tag = *reinterpret_cast<const uint32_t*>(p);
      x->unsafeReset(tag);
      variantApp<void, variantGenRead, void, tuple<Ts...>, imagefile*, const void*, size_t>::apply(tag, x->unsafePayload(), f, p, Reflect::tagOffset());
    }
  };

// store variants with named constructors
struct printVF {
  std::ostringstream* ss;
  printVF(std::ostringstream* ss) : ss(ss) { }
  template <typename T>
  void visit(const char* n, int, const T& x) {
    *this->ss << n << "=" << x;
  }
};
template <typename T>
  inline std::string showV(const T& x) {
    std::ostringstream ss;
    ss << "|";
    printVF pvf(&ss);
    x.gvisit(pvf);
    ss << "|";
    return ss.str();
  }

struct descVariantF {
  ty::Variant::Ctors* ctors;
  descVariantF(ty::Variant::Ctors* ctors) : ctors(ctors) { }

  template <typename T>
  void ctor(const char* n, int id) {
    this->ctors->push_back(ty::Variant::Ctor(n, id, store<T>::storeType()));
  }
};

struct calcVSizeF {
  size_t* maxSize;
  size_t* maxAlign;
  calcVSizeF(size_t* maxSize, size_t* maxAlign) : maxSize(maxSize), maxAlign(maxAlign) { *this->maxSize = 0; *this->maxAlign = sizeof(uint32_t); }

  template <typename T>
  void ctor(const char*, int) {
    *this->maxSize  = std::max<size_t>(*this->maxSize,  store<T>::size());
    *this->maxAlign = std::max<size_t>(*this->maxAlign, store<T>::alignment());
  }
};

template <typename T>
  struct store<T, typename tbool<T::is_hmeta_variant>::type> {
    using VT = typename T::as_variant_type;
    static const bool can_memcpy = store<VT>::can_memcpy;

    static ty::desc storeType() {
      ty::Variant::Ctors cs;
      descVariantF f(&cs);
      T::meta(f);
      return ty::variant(cs);
    }

    static void write(imagefile* f, void* p,       const T& x) { store<VT>::write(f, p, *reinterpret_cast<const VT*>(&x)); }
    static void read (imagefile* f, const void* p, T*       x) { store<VT>::read (f, p, reinterpret_cast<VT*>(x)); }

    static size_t size() { return store<VT>::size(); }
    static size_t alignment() { return store<VT>::alignment(); }
  };

// store opaque type aliases
template <typename T>
  struct store<T, typename tbool<T::is_hmeta_alias>::type> {
    using RT = typename T::type;

    static ty::desc storeType() { return ty::prim(T::name(), store<RT>::storeType()); ; }

    static const bool  can_memcpy = store<RT>::can_memcpy;
    static size_t      size()                                         { return store<RT>::size(); }
    static size_t      alignment()                                    { return store<RT>::alignment(); }
    static void        write(imagefile* f, void* p,       const T& x) { store<RT>::write(f, p, x.value); }
    static void        read (imagefile* f, const void* p, T* x)       { store<RT>::read(f, p, &x->value); }
  };

/***********************
 *
 * user API on top of type translation and low-level file access
 *
 ***********************/

struct seriesi {
  virtual ~seriesi() = default;
  virtual const ty::desc& typeDef() const = 0;
};

// where are the values in a stored array batch?
//
// (hobbes doesn't align a variant to more than 8 bytes, even one with an int128 in it)
template <typename T, typename P = void>
  struct batchValues {
    static size_t offset() { return carrayDataOffset(store<T>::alignment()); }
  };
template <typename ... Ts>
  struct batchValues<variant<Ts...>> {
    static size_t offset() { return sizeof(size_t); }
  };
template <typename T>
  struct batchValues<T, typename tbool<T::is_hmeta_variant>::type> {
    static size_t offset() { return sizeof(size_t); }
  };

// how much space does a stored array batch use?
//
// a reader takes the batch size out of the series type stored in the file, so
// it has to be bounded before it is multiplied by the element size: a product
// that wraps gives a batch of a few bytes (or none at all) that passes every
// check made on the result. The bound leaves room for the count word and for
// the padding up to the next word, so the sum cannot wrap either.
template <typename T>
  inline size_t batchByteCount(size_t batchSize) {
    const size_t esz = store<T>::size();
    if (esz != 0 && batchSize > (std::numeric_limits<size_t>::max() - batchValues<T>::offset() - sizeof(size_t)) / esz) {
      throw std::runtime_error(
        "series batch size (" + hobbes::string::from(batchSize) + ") overflows with values of " + hobbes::string::from(esz) + " bytes"
      );
    }
    return batchValues<T>::offset() + align<size_t>(esz*batchSize, sizeof(size_t));
  }

// interface to incrementally write into a stored series
template <typename T>
  class wseries : public seriesi {
  public:
    wseries(imagefile* f, const std::string& seqname, size_t batchSize, const ty::desc& tdef = store<T>::storeType()) : tdef(tdef), f(f), seqname(seqname), batchSize(batchSize), writeCB([](uint64_t){}) {
      // (a batch that can't be laid out is refused before anything is allocated for it)
      batchByteCount<T>(this->batchSize);

      // determine sequence types
      this->stdef = storedSeqType(this->tdef, this->batchSize, batchValues<T>::offset());

      // allocate space for this sequence and prepare to write
      auto b = this->f->bindings.find(this->seqname);
      if (b == this->f->bindings.end()) {
        // this sequence is not yet defined

        // allocate the root node with a fresh batch
        size_t dloc = findSpace(this->f, pagetype::data, sizeof(size_t), sizeof(size_t));
        auto* rootRef = reinterpret_cast<uint64_t*>(mapFileData(this->f, dloc, sizeof(uint64_t)));
        *rootRef = initSeqNode();
        unmapFileData(this->f, rootRef, sizeof(uint64_t));

        // define the sequence variable with this type/location
        addBinding(this->f, this->seqname, ty::encoding(this->stdef), dloc);
      } else {
        // the sequence is already defined, make sure it has the right type def and then resume writing to it
        if (!equivModOffset(ty::decode(b->second.type), this->stdef)) {
          throw std::runtime_error(
            "File defines series '" + seqname + "' with inconsistent type:\n" + 
            "  Expected: " + ty::show(this->stdef) + "\n" +
            "  Actual:   " + ty::show(ty::decode(b->second.type))
          );
        } else {
          const auto* rootRef = reinterpret_cast<const uint64_t*>(mapFileDataInFile(this->f, b->second.offset, sizeof(uint64_t), "series root"));
          initFromSeqNode(*rootRef);
          unmapFileData(this->f, rootRef, sizeof(uint64_t));
        }
      }
    }
    ~wseries() = default;

    const ty::desc&    typeDef()  const override { return this->tdef; }
    const std::string& name()     const { return this->seqname; }
    imagefile*         file()     const { return this->f; }

    void operator()(const T& x) {
      // (there is always room for this value: this writer counts what it has put in the batch for itself,
      //  and never leaves a full batch as the current one)
      store<T>::write(this->f, this->batchHead, x);

      // if this value fills the batch, allocate the next batch before the value is counted
      // (allocation can fail, and a full batch left as the current one has no room for the next value,
      //  so in that case this value is not written and the write position stays where it is)
      bool     batchFull = this->batchUsed + 1 >= this->batchSize;
      newbatch nextBatch{};

      if (batchFull) {
        nextBatch = allocBatch(this->batchNextRef);
      }

      this->writeCB(this->batchDataRef+(this->batchHead-reinterpret_cast<uint8_t*>(this->batchCount)));
      this->batchHead += store<T>::size();

      // (the count in the file is for readers: this writer's own count is what it goes by,
      //  as something else with the file open may have changed the stored one)
      *this->batchCount = ++this->batchUsed;

      if (batchFull) {
        uint64_t* oldBatchCount = this->batchCount;
        startBatch(nextBatch);
        unmapFileData(this->f, oldBatchCount, batchByteCount<T>(this->batchSize));
      }
    }
  public:
    void setWriteCB(const std::function<void(uint64_t)>& f) {
      if (this->writeCB) {
        auto tmpCB = this->writeCB;
        this->writeCB = [=](uint64_t fpos) { tmpCB(fpos); f(fpos); };
        return;
      }
      this->writeCB = f;
    }
  private:
    ty::desc tdef;  // the type for a single sequence value
    ty::desc stdef; // the type for the whole sequence

    imagefile*                    f;          // the file we're writing into
    std::string                   seqname;    // the name of this sequence in the file
    size_t                        batchSize;  // the size of each batch of values within a node
    std::function<void(uint64_t)> writeCB;    // post-write logic (e.g. for sequencing writes across multiple series)

    struct batchdef {
      uint64_t varCtor;  // the 'variant tag' for this batch, by the earlier type description: 0=null, 1=batch*link pair
      uint64_t batchRef; // ref to batch array data
      uint64_t nextRef;  // link to next batchdef
    };

    uint64_t  batchDataRef; // file-pointer to batch array start
    uint64_t* batchCount;   // the count of values written in the current batch
    uint8_t*  batchHead;    // pointer to the next location to write a value
    uint64_t  batchNextRef; // file-pointer to the next batch node (should always point to a null node in the writer)
    size_t    batchUsed;    // how many values this writer has put in the current batch (the stored count is never read back for this)

    // a batch that has been allocated for a null node, but that the node doesn't refer to yet
    struct newbatch {
      batchdef* node;       // the (mapped) null node to promote
      uint64_t  batchRef;   // file-pointer to the new batch array
      uint64_t* batchCount; // the (mapped) new batch array
      uint64_t  nextRef;    // file-pointer to the null node that will follow the promoted one
    };

    // allocate an initial node (just used when defining a sequence variable for the first time)
    uint64_t initSeqNode() {
      auto r = allocNullNode();
      promoteNullNode(r);
      return r;
    }

    // does a node ref designate a null (uninitialized) node?
    bool isNullNode(uint64_t r) {
      auto* n   = reinterpret_cast<batchdef*>(mapFileDataInFile(this->f, r, sizeof(batchdef), "series node"));
      bool  ret = n->varCtor == 0;
      unmapFileData(this->f, n, sizeof(batchdef));
      return ret;
    }

    // what node follows another?
    uint64_t nextNodeRef(uint64_t r) {
      auto* n   = reinterpret_cast<batchdef*>(mapFileDataInFile(this->f, r, sizeof(batchdef), "series node"));
      auto  ret = n->nextRef;
      unmapFileData(this->f, n, sizeof(batchdef));
      return ret;
    }

    // load initial state from existing persisted sequence
    void initFromSeqNode(uint64_t r) {
      // the links between nodes come out of the file, so this walk to the
      // last node has to end even if they do not
      size_t steps = 0;

      while (!isNullNode(r)) {
        ensureLinksEndInFile(this->f, ++steps, sizeof(batchdef), "series node");
        auto s = nextNodeRef(r);
        if (!isNullNode(s)) {
          r = s;
        } else {
          // now 'r' must be the last node with data
          // initialize local state from it
          auto* n = reinterpret_cast<batchdef*>(mapFileDataInFile(this->f, r, sizeof(batchdef), "series node"));

          this->batchDataRef = n->batchRef;
          this->batchNextRef = n->nextRef;

          unmapFileData(this->f, n, sizeof(batchdef));

          this->batchCount   = reinterpret_cast<uint64_t*>(mapFileDataInFile(this->f, this->batchDataRef, batchByteCount<T>(this->batchSize), "series batch"));
          this->batchHead    = reinterpret_cast<uint8_t*>(this->batchCount) + batchValues<T>::offset();

          // just if this local state leaves us at a full batch, then we'd need to jump to the next batch
          // (the count is read once: it is in the file, where it can change between two reads)
          size_t stored = *this->batchCount;
          if (stored < this->batchSize) {
            this->batchHead += stored * store<T>::size();
            this->batchUsed  = stored;
            return;
          } else {
            unmapFileData(this->f, this->batchCount, batchByteCount<T>(this->batchSize));
            r = s;
            break;
          }
        }
      }

      promoteNullNode(r);
    }

    // initially allocate a '()+((carray T n)*x@?)' node with the null '()' case
    uint64_t allocNullNode() {
      return findSpace(this->f, pagetype::data, sizeof(batchdef), alignof(uint64_t));
    }

    // mutate a stored '()+((carray T n)*x@?)' value from the left '()' case to the right '(carray T n)*x@?' case
    void promoteNullNode(uint64_t nodeRef) {
      startBatch(allocBatch(nodeRef));
    }

    // allocate what's needed to promote a null node, without touching the node or the state of this writer
    // (any step of this can fail, and the writer has to be usable as it was if one does)
    newbatch allocBatch(uint64_t nodeRef) {
      auto bsz = batchByteCount<T>(this->batchSize);

      newbatch b;
      b.batchRef   = findSpace(this->f, pagetype::data, bsz, batchValues<T>::offset());
      b.nextRef    = allocNullNode();
      b.node       = reinterpret_cast<batchdef*>(mapFileData(this->f, nodeRef, sizeof(batchdef)));
      try {
        b.batchCount = reinterpret_cast<uint64_t*>(mapFileData(this->f, b.batchRef, bsz));
      } catch (...) {
        unmapFileData(this->f, b.node, sizeof(batchdef));
        throw;
      }
      return b;
    }

    // promote a null node to its allocated batch, and continue writing there
    void startBatch(const newbatch& b) {
      b.node->batchRef = b.batchRef;
      b.node->nextRef  = b.nextRef;
      b.node->varCtor  = 1;

      this->batchDataRef = b.batchRef;
      this->batchCount   = b.batchCount;
      this->batchHead    = reinterpret_cast<uint8_t*>(this->batchCount) + batchValues<T>::offset();
      this->batchNextRef = b.nextRef;
      this->batchUsed    = 0;

      unmapFileData(this->f, b.node, sizeof(batchdef));
    }
  };
template <typename ... Wss>
  struct seqVar {
    static void stepEnc(ty::Variant::Ctors*, size_t*, const Wss& ...) { }
    static ty::desc storeType(imagefile*, const Wss& ...) { return ty::prim("unit"); }
    static void setWriteCBs(uint32_t, const std::function<void(uint32_t,uint64_t)>&, Wss& ...) { }
  };
template <typename Ws, typename ... Wss>
  struct seqVar<Ws, Wss...> {
    static void stepEnc(ty::Variant::Ctors* cs, size_t* c, const Ws& s, const Wss& ... wss) {
      cs->push_back(ty::Variant::Ctor(s.name(), *c, ty::fileRef(s.typeDef())));
      ++*c;
      seqVar<Wss...>::stepEnc(cs, c, wss...);
    }
    static ty::desc storeType(imagefile* f, const Ws& s, const Wss& ... wss) {
      if (f != s.file()) {
        throw std::runtime_error("Error, can't sequence series stored in different files");
      }
      ty::Variant::Ctors cs;
      size_t c = 0;
      stepEnc(&cs, &c, s, wss...);
      return ty::variant(cs);
    }
    static void setWriteCBs(uint32_t id, const std::function<void(uint32_t,uint64_t)>& fn, Ws& s, Wss& ... wss) {
      s.setWriteCB([id,fn](uint64_t p) { fn(id, p); });
      seqVar<Wss...>::setWriteCBs(id+1, fn, wss...);
    }
  };
template <typename ... Wss>
  class wsseq : public seriesi {
  public:
    wsseq(imagefile* f, const std::string& n, Wss& ... wss) : log(f, n, 10000, seqVar<Wss...>::storeType(f, wss...)) {
      seqVar<Wss...>::setWriteCBs(0, [this](uint32_t id, uint64_t p){this->log(std::pair<size_t,size_t>(id,p));}, wss...);
    }
    ~wsseq() = default;
    const ty::desc& typeDef()  const override { return this->log.typeDef(); }
  private:
    // (a variant with a 4 byte tag and a file reference, written as two words so that there's no
    //  padding between them to write whatever was in memory)
    wseries<std::pair<size_t,size_t>> log;
  };

// a structured data file opened for output
class writer {
public:
  writer(imagefile* f) : f(f) {
  }
  writer(const std::string& fname) : f(openFile(fname, false)) {
  }
  ~writer() {
    closeFile(this->f);
    for (const auto& s : this->ss) {
      delete s.second;
    }
  }

  template <typename T>
    wseries<T>& series(const std::string& n, size_t batchSize = 10000) {
      auto s = this->ss.find(n);
      if (s != this->ss.end()) {
        if (s->second->typeDef() == store<T>::storeType()) {
          return *reinterpret_cast<wseries<T>*>(s->second);
        } else {
          throw std::runtime_error("Inconsistent usage of '" + n + "' as type " + ty::show(store<T>::storeType()) + " (but declared as type " + ty::show(s->second->typeDef()) + ")");
        }
      } else {
        auto r = new wseries<T>(this->f, n, batchSize);
        this->ss[n] = r;
        return *r;
      }
    }

  template <typename ... Wss>
    void recordOrdering(const std::string& n, Wss& ... wss) {
      auto s = this->ss.find(n);
      if (s != this->ss.end()) {
        ty::desc tdesc = seqVar<Wss...>::storeType(this->f, wss...);

        if (s->second->typeDef() != tdesc) {
          throw std::runtime_error("Inconsistent usage of '" + n + "' as type " + ty::show(tdesc) + " (but declared as type " + ty::show(s->second->typeDef()) + ")");
        }
      } else {
        this->ss[n] = new wsseq<Wss...>(this->f, n, wss...);
      }
    }

  template <typename T, typename P = typename std::enable_if<store<T>::can_memcpy>::type>
    T* define(const std::string& n) {
      // is this binding defined already?
      auto b = this->f->bindings.find(n);
      if (b == this->f->bindings.end()) {
        // binding not defined, now is the time to do it
        size_t dloc = findSpace(this->f, pagetype::data, sizeof(T), alignof(T));
        addBinding(this->f, n, ty::encoding(store<T>::storeType()), dloc);
        return reinterpret_cast<T*>(mapFileData(this->f, dloc, sizeof(T)));
      } else {
        // binding already defined, just make sure that the types match
        if (b->second.type != ty::encoding(store<T>::storeType())) {
          throw std::runtime_error(
            "File already defines '" + n + "' but with an inconsistent type.\n" +
            "  Expected: " + ty::show(store<T>::storeType()) + "\n"
            "  Actual:   " + ty::show(ty::decode(b->second.type))
          );
        }
        return reinterpret_cast<T*>(mapFileDataInFile(this->f, b->second.offset, sizeof(T), "definition"));
      }
    }

  template <typename T>
    void define(const std::string& n, const T& x) {
      // is this binding defined already?
      auto b = this->f->bindings.find(n);
      if (b == this->f->bindings.end()) {
        // binding not defined, now is the time to do it
        size_t dloc = findSpace(this->f, pagetype::data, store<T>::size(), store<T>::alignment());
        addBinding(this->f, n, ty::encoding(store<T>::storeType()), dloc);
        auto* p = reinterpret_cast<uint8_t*>(mapFileData(this->f, dloc, store<T>::size()));
        store<T>::write(this->f, p, x);
        unmapFileData(this->f, p, store<T>::size());
      } else {
        // binding already defined, just make sure that the types match
        if (b->second.type != ty::encoding(store<T>::storeType())) {
          throw std::runtime_error(
            "File already defines '" + n + "' but with an inconsistent type.\n" +
            "  Expected: " + ty::show(store<T>::storeType()) + "\n"
            "  Actual:   " + ty::show(ty::decode(b->second.type))
          );
        }
        auto* p = reinterpret_cast<uint8_t*>(mapFileDataInFile(this->f, b->second.offset, store<T>::size(), "definition"));
        store<T>::write(this->f, p, x);
        unmapFileData(this->f, p, store<T>::size());
      }
    }

  template <typename T, typename P = typename std::enable_if<store<T>::can_memcpy>::type>
    array<T>* defineArray(const std::string& n, size_t len) {
      // is this binding defined already?
      auto b = this->f->bindings.find(n);
      if (b == this->f->bindings.end()) {
        // binding not defined, now is the time to do it
        size_t dloc = findSpace(this->f, pagetype::data, sizeof(size_t)+len*sizeof(T), std::max<size_t>(sizeof(size_t), alignof(T)));
        addBinding(this->f, n, ty::encoding(ty::array(store<T>::storeType())), dloc);
        
        auto* result = reinterpret_cast<array<T>*>(mapFileData(this->f, dloc, sizeof(size_t)+len*sizeof(T)));
        result->size = len;
        return result;
      } else {
        // binding already defined, make sure that the types match
        if (b->second.type != ty::encoding(ty::array(store<T>::storeType()))) {
          throw std::runtime_error(
            "File already defines '" + n + "' but with an inconsistent type.\n" +
            "  Expected: " + ty::show(ty::array(store<T>::storeType())) + "\n"
            "  Actual:   " + ty::show(ty::decode(b->second.type))
          );
        }

        // map the array as it is stored (where it is and how long it is both come out of the file)
        // but make sure that the array is stored with the expected length
        auto* result = reinterpret_cast<array<T>*>(mapStoredArray(this->f, b->second.offset, sizeof(T), "array definition"));

        if (result->size != len) {
          size_t slen = result->size;
          unmapFileData(this->f, result, sizeof(size_t)+slen*sizeof(T));

          throw std::runtime_error(
            "File defines '" + n + "' with type " + ty::show(ty::array(store<T>::storeType())) +
            " but with length=" + hobbes::string::from(slen) +
            " though expected length=" + hobbes::string::from(len)
          );
        }

        return result;
      }
    }

  void signal() { 
    seekAbs(this->f, 0);
    write(this->f, static_cast<uint8_t>(0x0d));
  }

  imagefile* fileData() { return this->f; }
  const imagefile* fileData() const { return this->f; }
private:
  using wseriess = std::map<std::string, seriesi *>;
  imagefile* f;
  wseriess   ss;
};

// utility to wait for updates to a file (per platform)
inline long fsWaitTickMS() {
  struct timeval t;
  if (gettimeofday(&t, nullptr) == 0) {
    return (t.tv_sec*1000)+(t.tv_usec/1000);
  } else {
    return 0;
  }
}

#if defined(__APPLE__) && defined(__MACH__)

// macOS uses 'kqueue' to wait for filesystem events

class file_watch {
public:
  file_watch(const std::string&, int wfd) {
    this->kq = kqueue();
    if (this->kq < 0) {
      throw std::runtime_error("Failed to allocate kqueue: " + std::string(strerror(errno)));
    }

    struct kevent ke;
    EV_SET(&ke, wfd, EVFILT_VNODE, EV_ADD, NOTE_DELETE | NOTE_WRITE, 0, 0);
    if (kevent(this->kq, &ke, 1, 0, 0, 0) == -1) {
      throw std::runtime_error("Failed to add FD to kqueue: " + std::string(strerror(errno)));
    }
  }
  ~file_watch() {
    close(this->kq);
  }

  int wait(int maxWaitMS) {
    if (maxWaitMS == 0) {
      return 0;
    } else if (maxWaitMS < 0) {
      struct kevent evts[64];
      kevent(this->kq, 0, 0, evts, sizeof(evts)/sizeof(evts[0]), 0);
      return maxWaitMS;
    } else {
      auto t0 = fsWaitTickMS();

      struct timespec timeout;
      timeout.tv_sec  = maxWaitMS / 1000;
      timeout.tv_nsec = (maxWaitMS % 1000) * 1000000UL;

      struct kevent evts[64];
      kevent(this->kq, 0, 0, evts, sizeof(evts)/sizeof(evts[0]), &timeout);

      int r = maxWaitMS - (fsWaitTickMS() - t0);
      return r > 0 ? r : 0;
    }
  }
private:
  int kq;
};

#else

// Linux uses inotify to signal filesystem events and e.g. epoll to wait for updates

class file_watch {
public:
  file_watch(const std::string& path, int) {
    this->ifd = inotify_init();
    if (this->ifd < 0) {
      throw std::runtime_error("Failed to initialize inotify (" + std::string(strerror(errno)) + ")");
    }
    if (inotify_add_watch(this->ifd, path.c_str(), IN_MODIFY | IN_CREATE | IN_DELETE) < 0) {
      throw std::runtime_error("failed to watch file: " + path + " (" + strerror(errno) + ")");
    }

    this->ep = epoll_create(1);
    if (this->ep < 0) {
      throw std::runtime_error("Failed to allocate epoll FD: " + std::string(strerror(errno)));
    }

    struct epoll_event evt;
    memset(&evt, 0, sizeof(evt));
    evt.events   = EPOLLIN | EPOLLPRI | EPOLLERR;
    evt.data.fd  = this->ifd;
    evt.data.ptr = nullptr;

    if (epoll_ctl(this->ep, EPOLL_CTL_ADD, this->ifd, &evt) != 0) {
      throw std::runtime_error("Failed to add inotify FD to epoll set: " + std::string(strerror(errno)));
    }
  }
  ~file_watch() {
    close(this->ep);
    close(this->ifd);
  }

  int wait(int maxWaitMS) const {
    if (maxWaitMS == 0) {
      return 0;
    } else if (maxWaitMS < 0) {
      struct epoll_event evts[64];
      epoll_wait(this->ep, evts, sizeof(evts)/sizeof(evts[0]), -1);
      return maxWaitMS;
    } else {
      auto t0 = fsWaitTickMS();

      struct epoll_event evts[64];
      int fds = epoll_wait(this->ep, evts, sizeof(evts)/sizeof(evts[0]), maxWaitMS);
      if (fds < 0) {
        return 0;
      }

      int r = maxWaitMS - (fsWaitTickMS() - t0);
      return r > 0 ? r : 0;
    }
  }
private:
  int ep;
  int ifd;
};
#endif

// interface to incrementally read a stored series
template <typename T>
  class rseries : public seriesi {
  public:
    rseries(imagefile* f, const std::string& seqname, const ty::desc& tdef, const binding& b) : tdef(tdef), f(f), fwatch(f->path, f->fd), batchSize(inferBatchSize(b.type)) {
      // determine value and sequence types
      this->stdef = storedSeqType(this->tdef, this->batchSize, batchValues<T>::offset());

      if (!equivModOffset(ty::decode(b.type), this->stdef)) {
        throw std::runtime_error(
          "File defines series '" + seqname + "' with inconsistent type:\n" + 
          "  Expected: " + ty::show(this->stdef) + "\n" +
          "  Actual:   " + ty::show(ty::decode(b.type))
        );
      }

      // load the initial batch
      auto* n = reinterpret_cast<uint64_t*>(mapFileDataInFile(this->f, b.offset, sizeof(size_t), "series root"));
      loadReadState(*n);
      unmapFileData(this->f, n, sizeof(size_t));
    }
    rseries(imagefile* f, const std::string& seqname) : rseries(f, seqname, store<T>::storeType(), loadBinding(f, seqname)) {
    }
    ~rseries() = default;

    const ty::desc& typeDef() const override { return this->tdef; }
    imagefile*      file()    const { return this->f; }

    bool next(T* x, int maxWaitMS = 0 /* <0 : infinite wait, 0 : no wait, >0 : wait up to milliseconds */) {
      if (!ensureReadability(maxWaitMS)) {
        return false;
      }

      store<T>::read(this->f, this->head, x);
      this->head += store<T>::size();
      ++this->headIndex;
      return true;
    }
  private:
    ty::desc tdef;  // the type for a single sequence value
    ty::desc stdef; // the type for the whole sequence

    imagefile* f;
    file_watch fwatch;
    size_t     batchSize;

    const uint64_t* headLen = nullptr;   // the mapped array count
    const uint8_t*  head;      // pointer into mapped array data (advanced as we read)
    size_t          headIndex; // read index into mapped array

    uint64_t curNodeRef;  // the batch node we're currently reading
    uint64_t nextNodeRef; // the next batch node after this one
    size_t   nodesFollowed = 0; // the nodes moved on to since the reader was made

    static const binding& loadBinding(imagefile* f, const std::string& seqname) {
      auto b = f->bindings.find(seqname);
      if (b == f->bindings.end()) {
        throw std::runtime_error("File does not define series '" + seqname + "'");
      }
      return b->second;
    }

    void loadReadState(uint64_t n) {
      // unload the current batch if necessary
      //
      // the node and the batch loaded below are at offsets read out of the
      // file, and either can be refused with an exception. So the batch is
      // forgotten as it is released: a caller that handles the exception and
      // reads again then finds no batch, reloads this node and is refused
      // again, where it used to read on through the batch just unmapped.
      auto bsz = batchByteCount<T>(this->batchSize);
      if (this->headLen) {
        const uint64_t* batch = this->headLen;
        this->headLen = nullptr;
        this->head    = nullptr;
        unmapFileData(this->f, batch, bsz);
      }

      // reset the read position to 0 for this batch
      this->curNodeRef = n;
      this->headIndex  = 0;

      // load the node data
      // each node looks like '()+((carray T n) * x@?)'
      const auto* d = reinterpret_cast<const uint64_t*>(mapFileDataInFile(this->f, n, 3*sizeof(uint64_t), "series node"));

      // if we're in the left '()' case, our state is "null"
      // else our state can be set to load the 'carray T n' batch in this node
      if (d[0] != 0u) {
        uint64_t batchRef = d[1];
        uint64_t nextRef  = d[2];
        unmapFileData(this->f, d, 3*sizeof(uint64_t));

        this->headLen     = reinterpret_cast<const uint64_t*>(mapFileDataInFile(this->f, batchRef, bsz, "series batch"));
        this->head        = reinterpret_cast<const uint8_t*>(this->headLen) + batchValues<T>::offset();
        this->nextNodeRef = nextRef;

        // the count stored with a batch says how much of it the writer has
        // filled, and it is only ever compared against the read index, so a
        // count larger than the batch read past the batch and on out of the
        // file. A batch holds batchSize values and no more.
        if (*this->headLen > this->batchSize) {
          uint64_t claimed = *this->headLen;
          unmapFileData(this->f, this->headLen, bsz);
          this->headLen = nullptr;
          this->head    = nullptr;
          throw std::runtime_error(
            "series batch claims " + hobbes::string::from(claimed) +
            " values out of a batch of " + hobbes::string::from(this->batchSize)
          );
        }
        return;
      } else {
        this->headLen     = nullptr;
        this->head        = nullptr;
        this->nextNodeRef = 0;
      }

      unmapFileData(this->f, d, 3*sizeof(uint64_t));
    }

    // is a stored node the left '()' case of '()+((carray T n) * x@?)'?
    bool isNullNode(uint64_t n) {
      const auto* d = reinterpret_cast<const uint64_t*>(mapFileDataInFile(this->f, n, 3*sizeof(uint64_t), "series node"));
      bool r = d[0] == 0;
      unmapFileData(this->f, d, 3*sizeof(uint64_t));
      return r;
    }

    // easy check to determine if we're in a state to read at least one value
    bool canRead() const {
      return this->headLen && this->headIndex < *this->headLen;
    }

    // ensure that the current state allows reading a value from the underlying stored sequence
    // this is 'true' when the current head index hasn't advanced past the current batch length
    // if we're at the end of the current batch, try to move to the next batch
    // if at the end of sequence, we may try to wait until the writer advances
    bool ensureReadability(int maxWaitMS) {
      do {
        // easy exit
        if (canRead()) {
          return true;
        }
        
        // if we're in a null node (ie: the root node is null), try to reload it
        if (!this->headLen) {
          loadReadState(this->curNodeRef);
          if (canRead()) {
            return true;
          }
        } else {
          // we can't advance in the current batch
          // so load the next batch if possible
          // then ensure readability in this successor batch
          // (followed for the edge case of a succession of empty batches)
          //
          // a node's successor is a stored offset like any other, so a node
          // that points at itself -- or at any node already visited -- is a
          // list with no end, and this walked it forever. A node occupies at
          // least three words, so a file cannot hold more distinct nodes than
          // that; past this many steps the links cannot all be to distinct
          // nodes, whatever order they are in.
          size_t steps = 0;
          const size_t maxSteps = 1 + (this->f->file_size / (3*sizeof(uint64_t)));

          while (this->nextNodeRef && !isNullNode(this->nextNodeRef)) {
            if (++steps > maxSteps) {
              throw std::runtime_error("series node links form a cycle");
            }
            // the same holds of the nodes followed over the reader's whole
            // life, and not only of those followed to find one value: nodes
            // that link in a circle and have values in their batches gave a
            // value at every call, and a loop of calls did not end. A series
            // is read forward only, so no node is followed twice, and the
            // count is held against the file as it is now (a reader may be
            // following a writer that is still adding nodes).
            ensureLinksEndInFile(this->f, ++this->nodesFollowed, 3*sizeof(uint64_t), "series node");
            loadReadState(this->nextNodeRef);
            if (canRead()) {
              return true;
            }
          }
        }
      }
      while ((maxWaitMS = fwatch.wait(maxWaitMS)) != 0);

      // we just couldn't get there
      return false;
    }
  };
class rordering {
public:
  rordering(imagefile* f, const std::string& seqname) : logDef(loadLogDef(f, seqname)), log(f, seqname, logDef.tdesc, *logDef.b) {
  }
  template <typename T>
    void match(const std::string& n, const std::function<void(const T&)>& cfn) {
      auto v = this->logDef.varDef.find(n);
      if (v == this->logDef.varDef.end()) {
        throw std::runtime_error("Constructor undefined in ordering: " + std::string(n));
      }
      if (ty::encoding(v->second.second) != ty::encoding(ty::fileRef(store<T>::storeType()))) {
        throw std::runtime_error(
          "Constructor '" + n + "' defined in ordering with inconsistent type.\n" + 
          "  Expected: " + ty::show(store<T>::storeType()) + "\n" +
          "  Actual:   " + ty::show(v->second.second)
        );
      }

      // bind a function to process values out of this ordering
      this->logDef.varBindings[v->second.first] = [cfn](imagefile* f, uint64_t offset) {
        void* d = mapFileDataInFile(f, offset, store<T>::size(), "ordering entry");
        T     t;

        store<T>::read(f, d, &t);
        cfn(t);
        
        unmapFileData(f, d, store<T>::size());
      };
    }
  bool next() {
    std::pair<uint32_t, uint64_t> cp;
    while (this->log.next(&cp)) {
      auto bf = this->logDef.varBindings.find(cp.first);
      if (bf != this->logDef.varBindings.end()) {
        bf->second(this->log.file(), cp.second);
        return true;
      }
    }
    return false;
  }
private:
  using VarDef = std::map<std::string, std::pair<uint32_t, ty::desc>>;
  using VarCtorBindings = std::unordered_map<uint32_t, std::function<void (imagefile *, uint64_t)>>;
  struct LogDef {
    // the encoded ordering variant type and seq binding
    ty::desc       tdesc;
    const binding* b;
    
    // the parsed ordering variant definition
    VarDef varDef;

    // bindings to specific cases of the ordering variant
    VarCtorBindings varBindings;
  };
  LogDef logDef;

  static LogDef loadLogDef(imagefile* f, const std::string& seqname) {
    auto b = f->bindings.find(seqname);
    if (b == f->bindings.end()) {
      throw std::runtime_error("File does not define series '" + seqname + "'");
    }
    
    LogDef r;
    r.tdesc = maybeStoredBatchType(b->second.type);
    r.b     = &b->second;

    if (!r.tdesc) {
      throw std::runtime_error("File does not define '" + seqname + "' as a series.");
    }

    if (r.tdesc->tid == PRIV_HPPF_TYCTOR_VARIANT) {
      for (const auto& ctor : reinterpret_cast<ty::Variant*>(r.tdesc.get())->ctors) {
        r.varDef[ctor.at<0>()] = std::pair<uint32_t, ty::desc>(ctor.at<1>(), ctor.at<2>());
      }
    }
    return r;
  }

  rseries<std::pair<uint32_t, uint64_t>> log;
};

// a structured data file opened for input
class reader {
public:
  reader(imagefile* f) : f(f) {
  }
  reader(const std::string& fname) : f(openFile(fname, true)) {
  }
  ~reader() {
    closeFile(this->f);
    for (const auto& s : this->ss) {
      delete s.second;
    }
  }

  template <typename T>
    rseries<T>& series(const std::string& name) {
      auto s = this->ss.find(name);
      if (s != this->ss.end()) {
        ty::desc tdesc = store<T>::storeType();

        if (s->second->typeDef() == tdesc) {
          return *reinterpret_cast<rseries<T>*>(s->second);
        } else {
          throw std::runtime_error("Inconsistent usage of '" + name + "' as type " + ty::show(tdesc) + " (but declared as type " + ty::show(s->second->typeDef()) + ")");
        }
      } else {
        auto r = new rseries<T>(this->f, name);
        this->ss[name] = r;
        return *r;
      }
    }

    rordering ordering(const std::string& name) {
      return rordering(this->f, name);
    }

  template <typename T, typename P = typename std::enable_if<store<T>::can_memcpy>::type>
    const T* definition(const std::string& n) {
      // is this binding defined?
      auto b = this->f->bindings.find(n);
      if (b == this->f->bindings.end()) {
        // binding not defined
        throw std::runtime_error(
          "Expected definition of '" + n + "' in file, but none was found"
        );
      } else {
        // binding defined, just make sure that the types match
        if (b->second.type != ty::encoding(store<T>::storeType())) {
          throw std::runtime_error(
            "File defines '" + n + "' but with an inconsistent type.:\n" +
            "  Expected: " + ty::show(store<T>::storeType()) + "\n"
            "  Actual:   " + ty::show(ty::decode(b->second.type))
          );
        }
        return reinterpret_cast<const T*>(mapFileDataInFile(this->f, b->second.offset, sizeof(T), "definition"));
      }
    }

  template <typename T>
    void definition(const std::string& n, T* x) {
      // is this binding defined?
      auto b = this->f->bindings.find(n);
      if (b == this->f->bindings.end()) {
        // binding not defined
        throw std::runtime_error(
          "Expected definition of '" + n + "' in file, but none was found"
        );
      } else {
        // binding defined, just make sure that the types match
        if (b->second.type != ty::encoding(store<T>::storeType())) {
          throw std::runtime_error(
            "File defines '" + n + "' but with an inconsistent type.:\n" +
            "  Expected: " + ty::show(store<T>::storeType()) + "\n"
            "  Actual:   " + ty::show(ty::decode(b->second.type))
          );
        }
        const auto* p = reinterpret_cast<const uint8_t*>(mapFileDataInFile(this->f, b->second.offset, store<T>::size(), "definition"));
        store<T>::read(this->f, p, x);
        unmapFileData(f, p, store<T>::size());
      }
    }

  template <typename T, typename P = typename std::enable_if<store<T>::can_memcpy>::type>
    const array<T>* arrayDefinition(const std::string& n) {
      // is this binding defined?
      auto b = this->f->bindings.find(n);
      if (b == this->f->bindings.end()) {
        // binding not defined
        throw std::runtime_error(
          "Expected definition of '" + n + "' in file, but none was found"
        );
      } else if (b->second.type == ty::encoding(ty::array(store<T>::storeType()))) {
        // the stored array length determines how much to map for the array
        return reinterpret_cast<const array<T>*>(mapStoredArray(this->f, b->second.offset, sizeof(T), "array definition"));
      } else if (b->second.type == ty::encoding(ty::fileRef(ty::array(store<T>::storeType())))) {
        const auto* offp = reinterpret_cast<const size_t*>(mapFileDataInFile(this->f, b->second.offset, sizeof(size_t), "array reference"));
        size_t off = *offp;
        unmapFileData(this->f, offp, sizeof(size_t));

        return reinterpret_cast<const array<T>*>(mapStoredArray(this->f, off, sizeof(T), "array definition"));
      } else {
        // binding defined, make sure that the types match
        throw std::runtime_error(
          "File defines '" + n + "' but with an inconsistent type.\n" +
          "  Expected: " + ty::show(ty::array(store<T>::storeType())) + "\n"
          "  Actual:   " + ty::show(ty::decode(b->second.type))
        );
      }
    }

  imagefile* fileData() { return this->f; }
  const imagefile* fileData() const { return this->f; }
private:
  using rseriess = std::map<std::string, seriesi *>;
  imagefile* f;
  rseriess   ss;
};

}}

#endif

