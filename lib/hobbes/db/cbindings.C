#include <atomic>
#include <hobbes/db/cbindings.H>
#include <hobbes/db/storeerrors.H>
#include <hobbes/db/file.H>

#include <limits>

using namespace hobbes::fregion;

namespace hobbes {

/*************************************************
 *
 * DynDModel0 : mechanical translation of dmodel0 from cfregion.H to accept dynamic symbol set bounds (rather than static bounds)
 *
 *************************************************/
struct DynCumFreqState {
  DynCumFreqState(uint8_t maxSymbol) : maxSymbol(maxSymbol) {
  }
  uint8_t maxSymbol;

  using index_t = uint16_t;
  using symbol = uint16_t;

  index_t symbolCount() const { return static_cast<index_t>(this->maxSymbol)+1; }
  symbol  esc()         const { return static_cast<symbol>(symbolCount()); }

  struct CModel {
    CModel(uint8_t maxSym) : symbols(nullptr), indexes(nullptr), cfreqs(nullptr) {
      size_t n = static_cast<size_t>(maxSym) + 2; // one extra for the escape symbol
      this->symbols = new symbol[n];
      this->indexes = new index_t[n];
      this->cfreqs  = new arithn::freq[n];
    }
    ~CModel() {
      delete[] this->symbols;
      delete[] this->indexes;
      delete[] this->cfreqs;
    }

    index_t       count;
    symbol*       symbols;
    index_t*      indexes;
    arithn::freq* cfreqs;

    arithn::code interval() const {
      return this->cfreqs[this->count];
    }

    bool findIndex(symbol s, index_t* k) const {
      *k = this->indexes[s];
      return *k < this->count;
    }

    bool find(symbol s, arithn::code* clow, arithn::code* chigh) const {
      index_t i;
      if (findIndex(s, &i)) {
        *clow  = this->cfreqs[i];
        *chigh = this->cfreqs[i+1];
        return true;
      }
      return false;
    }

    void find(arithn::code k, symbol* c, arithn::code* low, arithn::code* high) const {
      for (index_t i = 0; i < this->count; ++i) {
        if (k < this->cfreqs[i+1]) {
          *c    = this->symbols[i];
          *low  = this->cfreqs[i];
          *high = this->cfreqs[i+1];
          return;
        }
      }
      throw std::runtime_error("Corrupt compressed series, code point outside of its model's interval");
    }
  };
};

struct DynDModel0 : DynCumFreqState {
public:
  DynDModel0(imagefile* f, bool input, uint8_t maxSymbol) : DynCumFreqState(maxSymbol), f(f), pm(input, maxSymbol), cm(maxSymbol) {
  }
  ~DynDModel0() = default;

  using CFS = DynCumFreqState;
  using index_t = typename CFS::index_t;
  using symbol = typename CFS::symbol;
  using CModel = typename CFS::CModel;

  struct PModel {
    PModel(bool input, uint8_t maxSymbol) : freqs(nullptr), activeFreqs(nullptr), pc(nullptr), input(input), lc(0) {
      if (this->input) {
        size_t n = static_cast<size_t>(maxSymbol) + 1;
        this->freqs       = new arithn::freq[n];
        this->activeFreqs = new arithn::freq[n];
        this->pc          = &this->lc;
      }
    }
    ~PModel() {
      if (this->input) {
        delete[] freqs;
        delete[] activeFreqs;
      }
    }

    arithn::freq* freqs;        // freq[symbolCount()]
    arithn::freq* activeFreqs;  // freq[symbolCount()]
    arithn::freq* pc;
    bool          input;
    arithn::freq  lc;

    arithn::freq& c() const { return *this->pc; }
  };

  imagefile* f;
  PModel     pm;
  CModel     cm;

  void init(arithn::freq* modelData) {
    if (this->pm.input) {
      memcpy(this->pm.freqs,       modelData, sizeof(arithn::freq)*symbolCount());
      memcpy(this->pm.activeFreqs, modelData + symbolCount(), sizeof(arithn::freq)*symbolCount());
      this->pm.lc = *(modelData + 2*symbolCount());
    } else {
      this->pm.freqs = modelData;
      this->pm.activeFreqs = modelData + symbolCount();
      this->pm.pc = (modelData + 2*symbolCount());
    }

    initWithState();
  }

  void initWithState() {
    // don't build coding tables out of frequencies that the coder can't work with
    checkActiveFreqs(this->pm.activeFreqs, symbolCount());

    // get symbol frequencies in decreasing order
    std::vector<index_t> idxs(symbolCount());
    std::iota(idxs.begin(), idxs.end(), 0);
    std::sort(idxs.begin(), idxs.end(),
      [this](index_t i0, index_t i1) {
        if (this->pm.activeFreqs[i0] > this->pm.activeFreqs[i1]) {
          return true;
        } else if (this->pm.activeFreqs[i0] == this->pm.activeFreqs[i1]) {
          return i0 > i1;
        } else {
          return false;
        }
      }
    );

    // accumulate ordered symbol and cumulative frequency values
    size_t zerosAt = idxs.size();
    this->cm.count = 0;
    this->cm.cfreqs[0] = 0;
    for (size_t k = 0; k < idxs.size(); ++k) {
      index_t i = idxs[k];
      if (this->pm.activeFreqs[i] > 0) {
        this->cm.symbols[this->cm.count]         = static_cast<symbol>(i);
        this->cm.indexes[static_cast<symbol>(i)] = this->cm.count;
        this->cm.cfreqs [this->cm.count+1]       = this->cm.cfreqs[this->cm.count] + this->pm.activeFreqs[i];
        ++this->cm.count;
      } else {
        // 0 symbol count means that we don't expect this symbol (or any symbols after)
        zerosAt = k;
        break;
      }
    }

    // include the escape symbol if necessary
    if (this->cm.count < symbolCount()) {
      this->cm.symbols[this->cm.count] = esc();
      this->cm.indexes[esc()]          = this->cm.count;
      this->cm.cfreqs [this->cm.count] = (this->cm.count==0) ? 0 : (this->cm.cfreqs[this->cm.count-1]+this->pm.activeFreqs[this->cm.symbols[this->cm.count-1]]);
      ++this->cm.count;
      this->cm.cfreqs[this->cm.count]  = this->cm.cfreqs[this->cm.count-1]+1;
    } else {
      // no index to map back to for esc, it's gone
      this->cm.indexes[esc()] = this->cm.count;
    }

    // map all 0-freq symbols to invalid indexes
    for (size_t k = zerosAt; k < idxs.size(); ++k) {
      index_t i = idxs[k];
      this->cm.indexes[static_cast<symbol>(i)] = this->cm.count;
    }
  }

  void add(symbol s) {
    if (PRIV_HCFREGION_UNLIKELY(this->pm.c() == arithn::fmax)) {
      size_t fsz = sizeof(this->pm.freqs[0]) * symbolCount();
      memcpy(this->pm.activeFreqs, this->pm.freqs, fsz);
      initWithState();
      memset(this->pm.freqs, 0, fsz);
      this->pm.c() = 0;
    }
    ++this->pm.freqs[s];
    ++this->pm.c();
  }
};

static DynDModel0* makeDynDModel0(long file, bool input, uint8_t maxSymbol) {
  return new DynDModel0(reinterpret_cast<reader*>(file)->fileData(), input, maxSymbol);
}
static void destroyDynDModel0(DynDModel0* m) {
  delete m;
}

// read a compressed series of values
class UCReader {
public:
  UCReader(size_t fileRefVal, size_t node, size_t /*batchSize: unused*/) :
    fileRefVal(fileRefVal),
    readState(reinterpret_cast<reader*>(fileRefVal)->fileData()) {
    loadReadState(node);
  }

  uint8_t read(DynDModel0* dm) {
    using symbol = uint16_t;

    symbol s=0;
    arithn::code clow=0, chigh=0;
    auto iv = dm->cm.interval();

    dm->cm.find(this->readState.svalue(iv), &s, &clow, &chigh);
    this->readState.shift(clow, chigh, iv);

    if (s == dm->esc()) {
      auto escRange = dm->symbolCount();
      // check the escaped symbol at its full width, before it's narrowed and used as a table index
      arithn::code nc = this->readState.svalue(escRange);
      if (nc >= escRange) {
        throw std::runtime_error("Compressed escape symbol " + str::from(nc) + " is outside a model of " + str::from(escRange) + " symbols");
      }
      this->readState.shift(nc, nc+1, escRange);
      dm->add(static_cast<symbol>(nc));
      return static_cast<uint8_t>(nc);
    } else {
      dm->add(s);
      return static_cast<uint8_t>(s);
    }
  }

  bool step() {
    if (this->readState.buffer != nullptr) {
      ++this->readState.count;

      bool f = false;
      while (this->readState.count >= this->readState.buffer->count) {
        if (!loadNextNode()) {
          return false;
        }
        f = true;
      }
      return f;
    } else {
      return false;
    }
  }

  // move past each batch that ends before the value at index 'i', and return where that value is within its own batch
  // (a batch ends at its stored count, which is also where 'step' ends it and what the length of the series adds up)
  long seek(long i) {
    while (i >= 0 && this->readState.buffer != nullptr) {
      uint64_t count = this->readState.buffer->count;
      if (static_cast<uint64_t>(i) < count) {
        break;
      }
      i -= static_cast<long>(count);
      loadNextNode();
    }
    return i;
  }

  size_t fileRef() const {
    return this->fileRefVal;
  }

  // the end of the series, or of the data in this batch
  // (a decoder that has taken more bits than the batch holds is decoding
  //  nothing that was written, so count it as the end of the data)
  //
  // A batch can hold no values yet: the one that a series is made with, and
  // the one that a writer starts when it fills the batch before it. A reader
  // that is made on such a batch, or that skips to it, has had every value
  // that the batch counts, as one has that has stepped past the last of them.
  bool eof() {
    return this->readState.buffer == nullptr || this->readState.count >= this->readState.buffer->count || this->readState.pastEnd();
  }

  // the bits that can still be taken out of this batch
  size_t bitsLeft() {
    return (this->readState.buffer == nullptr) ? 0 : this->readState.bitsLeft();
  }

  // check a decoded array length against what is left of this batch,
  // and decide how much room to make for an array of a checked length
  // (see crbitstream::checkedArrayLength and crbitstream::arrayCapacity)
  size_t checkedArrayLength(size_t n) {
    if (this->readState.buffer == nullptr) {
      if (n > crbitstream::maxUnboundedArrayLength) {
        throw std::runtime_error("Invalid compressed array element count " + str::from(n) + " at the end of its series");
      }
      return n;
    }
    return this->readState.checkedArrayLength(n);
  }
  size_t arrayCapacity(size_t n) {
    return (this->readState.buffer == nullptr) ? 0 : this->readState.arrayCapacity(n);
  }

  size_t currentInitModel() const {
    if (this->readState.buffer == nullptr) {
      throw std::runtime_error("compressed series has no batch to take a model from");
    }
    return this->readState.buffer->initModel;
  }
private:
  size_t     fileRefVal;

  std::queue<uint64_t> batches;
  crbitstream readState;

  void loadReadState(uint64_t root) {
    // as in fregion::crseries: every node is queued before any is read, so
    // links that form a cycle would be queued without end
    size_t steps = 0;

    while (root != 0) {
      ensureLinksEndInFile(this->readState.file, ++steps, 3*sizeof(uint64_t), "compressed series node");
      auto* d = reinterpret_cast<uint64_t*>(mapFileDataInFile(this->readState.file, root, 3*sizeof(uint64_t), "compressed series node"));
      if (!isCSeqNode(d)) {
        root = 0;
      } else {
        this->batches.push(d[1]);
        root = d[2];
      }
      unmapFileData(this->readState.file, d, 3*sizeof(size_t));
    }

    loadNextNode();
  }

  bool loadNextNode() {
    // forget the current batch as it is released: mapping the next one can
    // fail, and the reader must not be left holding the one just unmapped
    releaseBatch();

    if (this->batches.empty()) {
      return false;
    } else {
      // load this compressed data segment (the caller will then need to init from `this->readState.buffer->initModel`)
      // (a batch whose bits are refused is released too, so that it isn't read with what was left of the one before it)
      try {
        this->readState.reset(mapCBatch(this->readState.file, this->batches.front()));
      } catch (...) {
        releaseBatch();
        throw;
      }
      this->batches.pop();
      return true;
    }
  }

  // (leaves the bit stream as it is at the end of a series, see crbitstream::finish)
  void releaseBatch() {
    const cbatch* batch = this->readState.buffer;
    this->readState.finish();
    if (batch != nullptr) {
      unmapFileData(this->readState.file, reinterpret_cast<const void*>(batch), sizeof(cbatch));
    }
  }
};

UCReader* makeUCReader(size_t fileRef, size_t node, size_t batchSize) {
  return new UCReader(fileRef, node, batchSize);
}
void destroyUCReader(UCReader* r) {
  delete r;
}

// a writer always stores every element of a fixed-length array, so one can't be read as any fewer
static long checkedUCFixedArrayLength(long n, long capacity) {
  if (n != capacity) {
    throw std::runtime_error(
      "Compressed fixed-array element count " + str::from(n) +
      " does not match capacity " + str::from(capacity));
  }
  return n;
}

bool ucReaderEOF(UCReader* r) {
  return r->eof();
}
size_t ucReaderBitsLeft(UCReader* r) {
  return r->bitsLeft();
}

// a decoded array length has to be one that the rest of the batch could hold
// (every element is decoded out of the bits still left in it)
long checkedUCArrayLength(UCReader* r, long n) {
  if (n < 0) {
    throw std::runtime_error("Invalid compressed array element count " + str::from(n));
  }
  return static_cast<long>(r->checkedArrayLength(static_cast<size_t>(n)));
}

// how many elements to make room for before decoding an array of a checked length 'n'
long ucArrayCapacity(UCReader* r, long n) {
  if (n <= 0) {
    return 0;
  }
  return static_cast<long>(r->arrayCapacity(static_cast<size_t>(n)));
}

// the batch size that a series is read with
//
// a writer starts a new batch as soon as a batch holds as many values as the
// batch size or more, so a series declared with a batch size of 0 has one
// value in each batch, and is read as if it were declared with 1
long checkedUCBatchSize(long batchSize) {
  return (batchSize < 1) ? 1 : batchSize;
}

// the length of a compressed series, out of the value counts stored in its batches
//
// each count comes out of the file, and no batch can hold more values than
// its file's bits can code, so a count past that (or a total past what the
// whole file could code) is refused before it's summed or used
//
// a count is not held to the declared batch size: a writer that stops between
// counting the last value of a batch and starting the next batch leaves a
// full batch behind, and the writer that resumes it adds one more value to it
// (reading stops at the bits in a batch, whatever its count says)
long checkedUCSeqLength(long fileRef, long root) {
  imagefile* f = reinterpret_cast<reader*>(fileRef)->fileData();

  auto maxValuesIn = [](size_t bits) -> size_t {
    return (bits >= std::numeric_limits<size_t>::max() / crbitstream::maxSymbolsPerBit) ? std::numeric_limits<size_t>::max() : bits * crbitstream::maxSymbolsPerBit;
  };

  size_t total = 0;
  size_t steps = 0;
  auto   node  = static_cast<uint64_t>(root);
  while (node != 0) {
    ensureLinksEndInFile(f, ++steps, 3*sizeof(uint64_t), "compressed series node");
    auto* d = reinterpret_cast<uint64_t*>(mapFileDataInFile(f, node, 3*sizeof(uint64_t), "compressed series node"));
    bool     last     = !isCSeqNode(d);
    uint64_t batchRef = d[1];
    node = d[2];
    unmapFileData(f, d, 3*sizeof(uint64_t));
    if (last) {
      break;
    }

    auto* b = mapCBatch(f, batchRef);
    uint64_t count = b->count;
    unmapFileData(f, b, sizeof(cbatch));

    // (the file can be appended to as it's read, so check against its current size)
    auto fits = [&]() {
      size_t maxValues = maxValuesIn(8*f->file_size + steps*(arithn::cbits+1));
      return count <= maxValues && total <= maxValues - count;
    };
    if (!fits() && !(loadFileSize(f) && fits())) {
      throw std::runtime_error(
        "Compressed series batch claims " + str::from(count) + " values, more than a " +
        str::from(f->file_size) + " byte file can hold");
    }
    total += count;
  }
  if (total > static_cast<size_t>(std::numeric_limits<long>::max())) {
    throw std::runtime_error("Compressed series length " + str::from(total) + " is too large");
  }
  return static_cast<long>(total);
}

// write a compressed series of values
UCWriter::UCWriter(writer* f, size_t root, size_t batchSize, size_t modelSize) : batchSize(batchSize), modelSize(modelSize), out(f->fileData()) {
  // load the head batch and initialize from it
  this->scratchModelRef = this->out.initFromRoot(root, modelSize);
  this->scratchModel    = reinterpret_cast<uint8_t*>(mapFileDataInFile(this->out.file, this->scratchModelRef, this->modelSize, "compressed series model"));
}

void UCWriter::write(DynDModel0* dm, uint8_t c) {
  // a model only has table entries and a coding interval for symbols up to
  // its own maxSymbol (less than 0xff for enumeration tags), so a symbol past
  // that has to be refused before it indexes the tables or reaches the coder
  if (c > dm->maxSymbol) {
    throw std::runtime_error("Compressed symbol " + str::from(static_cast<int>(c)) + " is outside a model of " + str::from(dm->symbolCount()) + " symbols");
  }

  arithn::code clow, chigh;
  if (dm->cm.find(c, &clow, &chigh)) {
    this->out.write(clow, chigh, dm->cm.interval());
  } else {
    if (dm->cm.find(dm->esc(), &clow, &chigh)) {
      this->out.write(clow, chigh, dm->cm.interval());
    }
    auto escRange = dm->symbolCount();
    this->out.write(static_cast<arithn::code>(c), static_cast<arithn::code>(c)+1, escRange);
  }
  dm->add(c);
}

// write a symbol, for compiled code
static void writeUCSymbol(UCWriter* w, DynDModel0* dm, uint8_t c) {
  keepingStoreErrors([&]() { w->write(dm, c); });
}

// write an enumeration tag as a symbol of its model
// (checked at its full width, so that narrowing it to a symbol can't turn an
// invalid tag like 256 into the valid tag 0)
static void writeUCEnumTag(UCWriter* w, DynDModel0* dm, int tag) {
  keepingStoreErrors([&]() {
    if (tag < 0 || tag > static_cast<int>(dm->maxSymbol)) {
      throw std::runtime_error("Compressed enumeration tag " + str::from(tag) + " is outside a model of " + str::from(dm->symbolCount()) + " symbols");
    }
    w->write(dm, static_cast<uint8_t>(tag));
  });
}

bool UCWriter::step() {
  // fence data storage and count increment
  std::atomic_thread_fence(std::memory_order_release);
  ++this->out.buffer->count;

  if (this->out.buffer->count < this->batchSize) {
    return false;
  } else {
    this->out.flush();

    // allocate/initialize the model for this bitstream segment (from the terminal state of the scratch model for the previous segment)
    uint64_t newScratchModelRef = findSpace(this->out.file, pagetype::data, this->modelSize, sizeof(size_t));
    auto* newScratchModel    = reinterpret_cast<uint8_t*>(mapFileData(this->out.file, newScratchModelRef, this->modelSize));
    memcpy(newScratchModel, this->scratchModel, this->modelSize);
    unmapFileData(this->out.file, this->scratchModel, this->modelSize);

    this->scratchModel = newScratchModel;

    // start a fresh batch whose init model is the final state of the previous batch
    this->out.stepBuffer(this->scratchModelRef, newScratchModelRef);
    this->scratchModelRef = newScratchModelRef;

    return true;
  }
}

size_t UCWriter::currentInitModel() const {
  return this->out.buffer->initModel;
}

uint8_t* UCWriter::currentInitModelData() const {
  return this->scratchModel;
}

UCWriter* makeUCWriter(size_t fileRef, size_t node, size_t batchSize, size_t modelSize) {
  return new UCWriter(reinterpret_cast<writer*>(fileRef), node, batchSize, modelSize);
}
void destroyUCWriter(UCWriter* w) {
  delete w;
}

// bind definitions related to compressed storage
void initCStorageFileDefs(FieldVerifier*, cc& c) {
  c.bind("ddmMake",    &makeDynDModel0);
  c.bind("ddmInit",    memberfn(&DynDModel0::init));
  c.bind("ddmDestroy", &destroyDynDModel0);

  c.bind("ucReaderMake",     &makeUCReader);
  c.bind("ucReaderStep",     memberfn(&UCReader::step));
  c.bind("ucReaderSeek",     memberfn(&UCReader::seek));
  c.bind("ucReaderEOF",      &ucReaderEOF);
  c.bind("ucReaderFileRef",  memberfn(&UCReader::fileRef));
  c.bind("ucReaderModel",    memberfn(&UCReader::currentInitModel));
  c.bind("ucReaderRead",     memberfn(&UCReader::read));
  c.bind("ucReaderDestroy",  &destroyUCReader);
  c.bind("ucFixedArrayLength", &checkedUCFixedArrayLength);
  c.bind("ucArrayLength",     &checkedUCArrayLength);
  c.bind("ucArrayCapacity",   &ucArrayCapacity);
  c.bind("ucSeqLength",       &checkedUCSeqLength);
  c.bind("ucBatchSize",       &checkedUCBatchSize);

  c.bind("ucWriterMake",      &makeUCWriter);
  c.bind("ucWriterStep",      memberfn(&UCWriter::step));
  c.bind("ucWriterModel",     memberfn(&UCWriter::currentInitModel));
  c.bind("ucWriterModelData", memberfn(&UCWriter::currentInitModelData));
  c.bind("ucWriterWrite",     &writeUCSymbol);
  c.bind("ucWriterWriteTag",  &writeUCEnumTag);
  c.bind("ucWriterDestroy",   &destroyUCWriter);
}

}

