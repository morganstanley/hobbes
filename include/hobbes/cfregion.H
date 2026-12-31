/*
 * cfregion : compressed structured data file I/O, identical to fregion except in recorded type structure
 *
 * the compression method implemented here is a very basic order-0 type-directed model, using arithmetic encoding to record entropy
 *
 * a compressed series is described with the type 'ae0seq T M N' and will contain a series of T values encoded with the model type M
 * this series looks like ^x.(()+(W*x)) as a stored linked list, and W represents a batch of compressed data
 * the batch type W stores:
 *   * a reference to the initial model state used
 *   * a reference to the latest model state within this batch
 *   * the latest arithmetic encoder state
 *   * a count of stored values
 *   * a linked list of blocks of bytes (the output bitstream)
 *   * the "write head" bit position in the last block
 */

#ifndef HOBBES_HCFREGION_H_INCLUDED
#define HOBBES_HCFREGION_H_INCLUDED

#include <queue>
#include <algorithm>
#include <atomic>
#include <chrono>
#include <numeric>
#include <thread>
#include <vector>

// the structured data file lib
#include "fregion.H"

namespace hobbes { namespace fregion {

#define PRIV_HCFREGION_LIKELY(x)   __builtin_expect((x),1)
#define PRIV_HCFREGION_UNLIKELY(x) __builtin_expect((x),0)
#define PRIV_HCFREGION_COUNTLZ(x)  __builtin_clz((x))

/*******************************************************
 *
 * cwbitstream / crbitstream : arithmetic encoding and decoding of bits
 *
 *******************************************************/

// parameters for arithmetic coding and modeling
struct arithn {
  using code = uint32_t;
  using freq = uint32_t;

  static constexpr uint32_t cbits    = 16;
  static constexpr code     cmax     = (code(1) << cbits) - code(1);
  static constexpr code     cfourth  = code(1) << (cbits-2);
  static constexpr code     chalf    = 2*cfourth;
  static constexpr code     c3fourth = 3*cfourth;

  static constexpr uint32_t fbits = 14;
  static constexpr freq     fmax  = (freq(1) << fbits) - freq(1);
};

// the serialized state of a batch of compressed data
// (an accurate description of this type will patch over the initModel, scratchModel, and headBitBuffer fields later)
DEFINE_STRUCT(
  cbatch,

  // file references to initial and final model state
  // the initial state allows a decompressor to begin reading,
  // the final state allows a resumed writer to resume writing
  (uint64_t, initModel),
  (uint64_t, scratchModel),

  // the arithmetic encoder state at the tail
  (arithn::code, low),
  (arithn::code, high),
  (uint32_t,     roll),

  // the index into the tail bit buffer where the next write will take place
  (uint32_t, bitIndex),

  // the count of decompressed values written into this bitstream
  (uint64_t, count),

  // a file reference to the head node in the linked list of bit buffers
  (uint64_t, headBitBuffer)
);

// a bit buffer segment (sized to fill one page)
// (an accurate description of this type will patch over the nextRef field later)
struct csegm {
  static constexpr size_t bitsLen = 4088;
  static constexpr size_t maxBits = bitsLen * 8;

  typedef uint8_t BitSeg[bitsLen];
};

DEFINE_STRUCT(
  cbatchseg,

  // a finite segment of (compressed) bits in this segment
  (csegm::BitSeg, bits),

  // a link to the next segment (or 0 if terminal)
  (uint64_t, nextRef)
);

// map a batch or a segment at an offset that comes out of the file
//
// their fields are loaded and stored atomically, and some machines (ARM) fault
// if an atomic access isn't aligned. A writer always allocates both aligned,
// so an offset that isn't was never one of theirs.
inline char* mapAlignedInFile(imagefile* f, uint64_t ref, size_t sz, const char* what) {
  if (ref % sizeof(size_t) != 0) {
    throw std::runtime_error(std::string(what) + " at offset " + hobbes::string::from(ref) + " is not aligned, file is corrupt");
  }
  return mapFileDataInFile(f, ref, sz, what);
}
inline cbatch* mapCBatch(imagefile* f, uint64_t ref) {
  return reinterpret_cast<cbatch*>(mapAlignedInFile(f, ref, sizeof(cbatch), "compressed series batch"));
}
inline cbatchseg* mapCSegment(imagefile* f, uint64_t ref) {
  return reinterpret_cast<cbatchseg*>(mapAlignedInFile(f, ref, sizeof(cbatchseg), "compressed series segment"));
}

// map a batch or a segment for a writer that goes on from what a file has
//
// A writer stores into what it maps: it clears the bits after the stored
// position of a batch's last segment and then puts bits there. So where a
// reader needs only that an offset is inside the file, a writer needs it to
// be where a batch or a segment can be: in pages that the file's own table
// has as data, which is where every one of them is allocated. An offset of 0,
// which a stored link has when it was never set, is the file's header.
inline void ensureInDataPages(imagefile* f, uint64_t ref, size_t sz, const char* what) {
  ensureDataInFile(f, ref, sz, what);
  const uint64_t page0 = ref / f->page_size;
  const uint64_t pageN = (ref + sz - 1) / f->page_size;
  for (uint64_t p = page0; p <= pageN; ++p) {
    if (ref == 0 || p >= f->pages.size() || f->pages[p].type() != pagetype::data) {
      throw std::runtime_error(std::string(what) + " at offset " + hobbes::string::from(ref) + " is not in the file's data, file is corrupt");
    }
  }
}
inline cbatch* mapCBatchToWrite(imagefile* f, uint64_t ref) {
  ensureInDataPages(f, ref, sizeof(cbatch), "compressed series batch");
  return mapCBatch(f, ref);
}
inline cbatchseg* mapCSegmentToWrite(imagefile* f, uint64_t ref) {
  ensureInDataPages(f, ref, sizeof(cbatchseg), "compressed series segment");
  return mapCSegment(f, ref);
}

// does a series go on at this node? (if so, what the node refers to can be read after this)
// (by a fence and not an atomic load, as nodes aren't only allocated here and nothing else needs them aligned)
inline bool isCSeqNode(const uint64_t* node) {
  bool r = *const_cast<const volatile uint64_t*>(node) != 0;
  std::atomic_thread_fence(std::memory_order_acquire);
  return r;
}

// an interface for user code to record batches of compressed data
// (user code also has to add 1 to the batch's 'count' after all of the symbols of each value are
//  written, with a release fence before it: readers look for more bits only when the count changes)
struct cwbitstream {
  // the file to use for new buffer allocations as needed
  imagefile* file;

  // the current batch and segment we're compressing into
  cbatch*    buffer;
  cbatchseg* seg;

  // batch nodes (a '()+([batch]@f*^x.|...|)' value)
  size_t* batchNode;

  // allocate an initial batch and prepare to write bits
  cwbitstream(imagefile* file) : file(file), buffer(nullptr), seg(nullptr), batchNode(nullptr) {
  }

  // initialize a root node from a pair of model states (init and final)
  uint64_t initFresh(uint64_t initModel, uint64_t scratchModel) {
    size_t nullNode = findSpace(this->file, pagetype::data, 3*sizeof(size_t), sizeof(size_t));
    size_t blankInitState[3] = {0,0,nullNode};
    this->batchNode = blankInitState;
    return stepBuffer(initModel, scratchModel);
  }

  // can a writer go on from the state stored with this batch?
  void checkWriteState() const {
    // every write assumes that the stored position is inside the current segment, or just at its end
    // (where a writer that couldn't allocate the next segment leaves it, and where the next write tries again)
    if (this->buffer->bitIndex > csegm::maxBits) {
      throw std::runtime_error("Compressed series has an invalid write position, can't append to it");
    }

    // and that the stored encoder range is one that the encoder itself leaves behind
    // (its top bits settled and shifted out, so that it's wider than any model's interval)
    arithn::code low  = this->buffer->low;
    arithn::code high = this->buffer->high;
    if (high > arithn::cmax || high < arithn::chalf || low >= arithn::chalf || (low >= arithn::cfourth && high < arithn::c3fourth)) {
      throw std::runtime_error("Compressed series has an invalid encoder state, can't append to it");
    }
  }

  // initialize from an already stored root node, return the final model reference found there
  uint64_t initFromRoot(uint64_t rootNode, size_t modelSize) {
    // the root, every link followed from it and the offsets in the batch
    // found at the end all come out of the file, so each is checked against
    // the file before it is mapped
    this->batchNode = reinterpret_cast<size_t*>(mapFileDataInFile(this->file, rootNode, 3*sizeof(size_t), "compressed series node"));

    // A node is empty (0) until a batch is stored with it (1). A writer fills
    // an empty node, so a node that is neither is not one to write to.
    const auto checkNode = [](const size_t* node, uint64_t ref) {
      if (node[0] > 1) {
        throw std::runtime_error("Compressed series node at offset " + hobbes::string::from(ref) + " is neither empty nor a batch, can't append to it");
      }
    };
    checkNode(this->batchNode, rootNode);

    // seek to the last buffer (where the next pointer goes to the null batch node)
    if (this->batchNode[0] == 1) {
      // (a walk that has to end even if the links do not)
      size_t steps = 0;

      auto* nextNode = reinterpret_cast<size_t*>(mapFileDataInFile(this->file, this->batchNode[2], 3*sizeof(size_t), "compressed series node"));
      while (nextNode[0] == 1) {
        ensureLinksEndInFile(this->file, ++steps, 3*sizeof(size_t), "compressed series node");
        unmapFileData(this->file, this->batchNode, 3*sizeof(size_t));
        this->batchNode = nextNode;
        nextNode = reinterpret_cast<size_t*>(mapFileDataInFile(this->file, this->batchNode[2], 3*sizeof(size_t), "compressed series node"));
      }
      // (the node after the last batch's is the one that the next batch is stored with)
      checkNode(nextNode, this->batchNode[2]);
      unmapFileData(this->file, nextNode, 3*sizeof(size_t));

      this->buffer = mapCBatchToWrite(this->file, this->batchNode[1]);
      checkWriteState();
    } else {
      // (the node is marked as used only once everything that it leads to is there)
      uint64_t batchRef = findSpace(this->file, pagetype::data, sizeof(cbatch), sizeof(size_t));
      uint64_t nextNode = findSpace(this->file, pagetype::data, 3*sizeof(size_t), sizeof(size_t));

      this->buffer = reinterpret_cast<cbatch*>(mapFileData(this->file, batchRef, sizeof(cbatch)));
      this->buffer->initModel     = findSpace(this->file, pagetype::data, modelSize, sizeof(size_t));
      this->buffer->scratchModel  = findSpace(this->file, pagetype::data, modelSize, sizeof(size_t));
      this->buffer->low           = 0;
      this->buffer->high          = arithn::cmax;
      this->buffer->roll          = 0;
      this->buffer->bitIndex      = 0;
      this->buffer->count         = 0;
      this->buffer->headBitBuffer = findSpace(this->file, pagetype::data, sizeof(cbatchseg), sizeof(size_t));

      this->batchNode[1] = batchRef;
      this->batchNode[2] = nextNode;
      std::atomic_thread_fence(std::memory_order_release);
      this->batchNode[0] = 1;
    }

    // seek to the end of the bitstream
    // (the segments are a linked list in the file too, bounded the same way)
    size_t segSteps = 0;

    this->seg = mapCSegmentToWrite(this->file, this->buffer->headBitBuffer);
    while (this->seg->nextRef != 0) {
      ensureLinksEndInFile(this->file, ++segSteps, sizeof(cbatchseg), "compressed series segment");
      auto* nextSeg = mapCSegmentToWrite(this->file, this->seg->nextRef);
      unmapFileData(this->file, this->seg, sizeof(cbatchseg));
      this->seg = nextSeg;
    }

    // a writer that was stopped in the middle of a symbol can leave bits past the stored position
    // (bits are put by adding them to zeroes, so make sure that there are only zeroes there)
    if (this->buffer->bitIndex < csegm::maxBits) {
      uint32_t byi = this->buffer->bitIndex>>3;
      uint32_t oc  = this->buffer->bitIndex&0x07;
      auto*    bs  = this->seg->bits;

      if ((bs[byi] >> oc) != 0) {
        bs[byi] &= static_cast<uint8_t>((1<<oc)-1);
      }
      for (++byi; byi < csegm::bitsLen; ++byi) {
        if (bs[byi] != 0) {
          bs[byi] = 0;
        }
      }
    }

    // (in a corrupt file, what was just cleared can have been the batch itself)
    checkWriteState();

    // let the caller initialize writing from the latest model state
    return this->buffer->scratchModel;
  }

  /*
   * how bits are put, and what a reader can see of it
   *
   * A reader may look at a batch at any time, with no lock, and has to be able
   * to decode every value that has been counted. It depends on this:
   *
   *   if all of the bits that a symbol settles are put, then they can be
   *   followed by a 1 and then only 0s, and that symbol (and every one before
   *   it) decodes. This is because an encoder's range always has its middle in
   *   it, once the settled bits are shifted out.
   *
   * So what a reader needs to know is just the position after the last bit of
   * some whole symbol. The bits are put past the stored position first, where
   * no reader takes them for bits of the stream, and then the position is
   * stored once for the symbol ('publish').
   *
   * Going on to a new segment takes three stores: the position is moved to the
   * end of the old segment, the new segment is linked, and the position is
   * moved to where it is in the new one. A stored position at the very end of
   * the last segment is what tells a reader to wait for the next store. The
   * segments are allocated before any bit of the symbol is put ('reserve'), so
   * that a writer can't be held up, or fail, with only part of it there.
   *
   * 'roll' is stored after the position: a reader that sees the position of a
   * symbol then sees at least as many bits as the ones before it are owed.
   */
  struct newsegm {
    uint64_t   ref;
    cbatchseg* seg;
  };

  // segments allocated but not used yet
  std::vector<newsegm> spares;

  // the segment whose link to the next one isn't stored yet, and what that link will be
  cbatchseg* unlinked     = nullptr;
  uint64_t   unlinkedNext = 0;

  // where the next bit goes in the current segment (the stored position catches up in 'publish')
  uint32_t pos = 0;

  template <typename T>
    static void store(T* p, T x) { __atomic_store_n(p, x, __ATOMIC_RELEASE); }

  void allocSegment() {
    newsegm n;
    n.ref = findSpace(this->file, pagetype::data, sizeof(cbatchseg), sizeof(size_t));
    n.seg = reinterpret_cast<cbatchseg*>(mapFileData(this->file, n.ref, sizeof(cbatchseg)));
    this->spares.push_back(n);
  }

  // make sure that there's a segment to go to for each one that 'bitc' bits from here will fill
  void reserve(size_t bitc) {
    size_t need = (bitc == 0) ? 0 : (this->buffer->bitIndex + bitc) / csegm::maxBits;
    while (this->spares.size() < need) {
      allocSegment();
    }
  }

  // go on to a new segment, from one that is full
  void stepSegment() {
    if (this->spares.empty()) {
      allocSegment();
    }
    newsegm n = this->spares.front();
    this->spares.erase(this->spares.begin());

    if (this->unlinked == nullptr) {
      this->unlinked     = this->seg;
      this->unlinkedNext = n.ref;
    } else {
      // (no reader can reach this segment until the first one is linked)
      this->seg->nextRef = n.ref;
      unmapFileData(this->file, this->seg, sizeof(cbatchseg));
    }
    this->seg = n.seg;
    this->pos = 0;
  }

  // let readers see the bits that were put
  inline void publish() {
    if (PRIV_HCFREGION_UNLIKELY(this->unlinked != nullptr)) {
      cbatchseg* full = this->unlinked;
      this->unlinked = nullptr;

      store(&this->buffer->bitIndex, static_cast<uint32_t>(csegm::maxBits));
      store(&full->nextRef,          this->unlinkedNext);
      store(&this->buffer->bitIndex, this->pos);
      unmapFileData(this->file, full, sizeof(cbatchseg));
    } else {
      store(&this->buffer->bitIndex, this->pos);
    }
  }

  // start a new buffer with a given initial model
  uint64_t stepBuffer(uint64_t initModel, uint64_t scratchModel) {
    // release the old batch
    if (this->buffer != nullptr) {
      unmapFileData(this->file, this->buffer, sizeof(cbatch));
    }

    // allocate and initialize a new buffer
    auto batchRef = findSpace(this->file, pagetype::data, sizeof(cbatch), sizeof(size_t));

    this->buffer                = reinterpret_cast<cbatch*>(mapFileData(this->file, batchRef, sizeof(cbatch)));
    this->buffer->initModel     = initModel;
    this->buffer->scratchModel  = scratchModel;
    this->buffer->low           = 0;
    this->buffer->high          = arithn::cmax;
    this->buffer->roll          = 0;
    this->buffer->bitIndex      = 0;
    this->buffer->count         = 0;
    this->buffer->headBitBuffer = findSpace(this->file, pagetype::data, sizeof(cbatchseg), sizeof(size_t));
    this->seg                   = reinterpret_cast<cbatchseg*>(mapFileData(this->file, this->buffer->headBitBuffer, sizeof(cbatchseg)));

    // allocate a new node to hold this new batch
    size_t  nodeSize = 3 * sizeof(size_t);
    size_t  nodeLoc  = findSpace(this->file, pagetype::data, nodeSize, sizeof(size_t));
    auto* newNode  = reinterpret_cast<size_t*>(mapFileData(this->file, nodeLoc, nodeSize));

    newNode[0] = 1;
    newNode[1] = batchRef;
    newNode[2] = this->batchNode[2];
    std::atomic_thread_fence(std::memory_order_release); // (what the new node leads to is there before the link to it)
    this->batchNode[2] = nodeLoc;

    unmapFileData(this->file, this->batchNode, nodeSize);
    this->batchNode = newNode;
    return nodeLoc;
  }

  // add some bits to the current segment, or new ones as needed (without publishing them)
  inline void addbits(uint8_t v, uint8_t bc) {
    // if an earlier attempt to start a new segment failed (e.g. no space available), the current segment is still full
    // (never write past it, try again to start a new segment instead)
    if (PRIV_HCFREGION_UNLIKELY(this->pos >= csegm::maxBits)) {
      stepSegment();
    }

    uint8_t  oc  = this->pos&0x07;
    uint8_t  ac  = 8-oc;
    uint32_t byi = this->pos>>3;

    this->seg->bits[byi] |= v << oc;
    if (bc > ac) {
      ++byi;

      if (byi == csegm::bitsLen) {
        stepSegment();
        this->seg->bits[0] |= v >> ac;
        this->pos = bc-ac;
      } else {
        this->seg->bits[byi] |= v >> ac;
        this->pos += bc;
      }
    } else {
      this->pos += bc;
      if (this->pos == csegm::maxBits) {
        stepSegment();
      }
    }
  }

  inline void addzeroes(uint32_t bitc) {
    // a run of zeroes can span any number of segments (an encoder roll is not bounded by the segment size)
    while (bitc >= csegm::maxBits - this->pos) {
      bitc -= csegm::maxBits - this->pos;
      stepSegment();
    }
    this->pos += bitc;
  }

  inline void addones(uint32_t bitc) {
    size_t odds = bitc&0x07;
    this->addbits((1<<odds)-1, odds);
    bitc -= odds;
    while (bitc > 0) {
      this->addbits(0xFF, 8);
      bitc -= 8;
    }
  }

  // put an arithmetic encoder bit with an associated roll
  // (as needed for the boundary condition in arithmetic encoder range selection to retain numeric precision)
  inline void add0roll(uint32_t roll) {
    switch (roll) {
    case 0: this->addzeroes(1);    break; // 0
    case 1: this->addbits(  2, 2); break; // 01
    case 2: this->addbits(  6, 3); break; // 011
    case 3: this->addbits( 14, 4); break; // 0111
    case 4: this->addbits( 30, 5); break; // 01111
    case 5: this->addbits( 62, 6); break; // 011111
    case 6: this->addbits(126, 7); break; // 0111111
    case 7: this->addbits(254, 8); break; // 01111111
    default:
      this->addbits(254, 8);
      this->addones(roll-7);
      break;
    }
  }
  inline void add1roll(uint32_t roll) {
    switch (roll) {
    case 0: this->addones(1);    break; // 1
    case 1: this->addbits(1, 2); break; // 10
    case 2: this->addbits(1, 3); break; // 100
    case 3: this->addbits(1, 4); break; // 1000
    case 4: this->addbits(1, 5); break; // 10000
    case 5: this->addbits(1, 6); break; // 100000
    case 6: this->addbits(1, 7); break; // 1000000
    case 7: this->addbits(1, 8); break; // 10000000
    default:
      this->addbits(1, 8);
      this->addzeroes(roll-7);
      break;
    }
  }

  // put some bits and publish them, whole symbol or not
  // (if there's no space for a new segment, the bits that fit are still put)
  template <typename F>
    inline void put(const F& add) {
      this->pos = this->buffer->bitIndex;
      try {
        add();
      } catch (...) {
        publish();
        throw;
      }
      publish();
    }
  void putbits(uint8_t v, uint8_t bc) { put([&]() { this->addbits(v, bc); }); }
  void put0roll(uint32_t roll)        { put([&]() { this->add0roll(roll); }); }
  void put1roll(uint32_t roll)        { put([&]() { this->add1roll(roll); }); }

  // how many bits are settled in a range?
  static size_t settledBits(arithn::code low, arithn::code high, uint32_t roll) {
    size_t n = 0;
    while (true) {
      if (high < arithn::chalf || low >= arithn::chalf) {
        n   += 1 + static_cast<size_t>(roll);
        roll = 0;
      } else if (low >= arithn::cfourth && high < arithn::c3fourth) {
        ++roll;
        low  -= arithn::cfourth;
        high -= arithn::cfourth;
      } else {
        return n;
      }
      low  = (low << 1) & arithn::cmax;
      high = ((high << 1) | 1) & arithn::cmax;
    }
  }

  // arithmetic encoding
  inline void write(arithn::code clow, arithn::code chigh, arithn::code cinterval) {
    // narrow and shift a copy of the encoder state, and store it back only once all of its bits have been put
    // (if there's no space for them then nothing is put or stored: the batch is as it was before this symbol,
    //  though a value is often many symbols, and those already written stay. What follows a value that failed
    //  part way in the same batch may not decode as it was written)
    arithn::code low  = this->buffer->low;
    arithn::code high = this->buffer->high;
    uint32_t     roll = this->buffer->roll;

    // (the stored range is wider than any model's interval, see 'checkWriteState', so 'r' is and each symbol
    //  has a code in it; lean/HobbesCore/ArithRange.lean, 'enc_narrow_ok', 'encStep_ok' and 'enc_exit')
    arithn::code r = high - low + 1;

    high = low + (r * chigh / cinterval) - 1;
    low  = low + (r * clow  / cinterval);

    // (a symbol settles 'cbits' bits at most, and those that were pending)
    this->pos = this->buffer->bitIndex;
    if (PRIV_HCFREGION_UNLIKELY(static_cast<size_t>(this->pos) + roll + 2*arithn::cbits >= csegm::maxBits)) {
      reserve(settledBits(low, high, roll));
    }

    // we need to account for overflow here and shift out bits as our range narrows
    // if high's most significant bit (MSB) goes from 1 to 0, we can shift out a 0
    // likewise if low's MSB goes from 0 to 1, we can shift out a 1
    // and we need to account for the case of near convergence where range precision is lost (accumulating a "roll" if the convergence is 01111... or 10000...)
    //
    // in order to speed up this process a little bit, we try to take steps larger than 1 bit at a time
    // so we check the count of leading 0s on high to step that many 0s
    // we check the count of 1s on low to step that many 1s
    while (true) {
      arithn::code bc = PRIV_HCFREGION_COUNTLZ(high)-16; // how many 0s can we step through from 'high'?
      if (bc > 0) {
        if (roll > 0) {
          this->add0roll(roll);
          roll = 0;
          this->addzeroes(bc-1);
        } else {
          this->addzeroes(bc);
        }
        low  = (low << bc) & arithn::cmax;
        high = ((high << bc) | ((1<<bc)-1)) & arithn::cmax;
      } else {
        bc = PRIV_HCFREGION_COUNTLZ(~(low | 0xFFFF0000))-16; // how many 1s can we step through from 'low'?
        if (bc > 0) {
          if (roll > 0) {
            this->add1roll(roll);
            roll = 0;
            this->addones(bc-1);
          } else {
            this->addones(bc);
          }
          low  = (low << bc) & arithn::cmax;
          high = ((high << bc) | ((1<<bc)-1)) & arithn::cmax;
        } else if (low >= arithn::cfourth && high < arithn::c3fourth) { // are we failing to converge and narrowing our range?
          ++roll;
          low  -= arithn::cfourth;
          high -= arithn::cfourth;

          low  = (low << 1) & arithn::cmax;
          high = ((high << 1) | 1) & arithn::cmax;
        } else {
          break;
        }
      }
    }

    publish();
    store(&this->buffer->roll, roll);
    this->buffer->low  = low;
    this->buffer->high = high;
  }

  // put the last bits of a full batch, enough to decode the last values in it whatever follows them
  // (a batch that isn't full yet doesn't have these bits, and a reader goes without them:
  //  see crbitstream::getbitAtEnd)
  inline void flush() {
    uint32_t roll = this->buffer->roll+1;
    reserve(static_cast<size_t>(roll)+1);
    this->pos = this->buffer->bitIndex;
    if (this->buffer->low < arithn::cfourth) {
      this->add0roll(roll);
    } else {
      this->add1roll(roll);
    }
    publish();
    store(&this->buffer->roll, 0U);
  }
};

// an arithmetic-encoded input bitstream
struct crbitstream {
  // the file to read out of
  imagefile* file;

  crbitstream(imagefile* file) : file(file), low(0), high(arithn::cmax) {
  }

  // the current batch and segment we're compressing out of
  const cbatch*    buffer = nullptr;
  const cbatchseg* seg;

  // the (read) arithmetic encoder state
  arithn::code low;
  arithn::code high;
  arithn::code value;

  // the index into seg->bits where the next read will happen
  uint32_t bitIndex;

  // the count of (decompressed) values read from the bitstream
  size_t count;

  // the count of bits taken from this batch's bitstream (lookahead included)
  size_t bitsRead = 0;

  // the most bits that can be taken from this batch (see bitLimit)
  size_t   limit         = 0;
  bool     limitKnown    = false;
  uint64_t limitTailRef  = 0;
  size_t   limitFullSegs = 0;

  // what was seen of the batch the last time that it was looked at (see bitLimit):
  // the count of values in it, and the count of bits put (never less than those of that many values)
  uint64_t seenCount = 0;
  size_t   bitsPut   = 0;

  // the index into seg->bits where the bits known to be put there end
  uint32_t segEnd = csegm::maxBits;

  // the most pending bits ('roll') that are believed of a batch
  //
  // the writer owes these bits and has only stored how many there are, so
  // nothing in the file shows that they're real. Each one doubles the odds
  // against it, so a writer never owes nearly this many unless it's given
  // values chosen to make it. If it does, the values coded since the first of
  // them can't be read until the writer puts them.
  static constexpr uint32_t maxPendingBits = csegm::maxBits;

  // how many times to look again for a writer to finish going on to a new segment
  //
  // most of these are 100 us apart, so this takes 10 ms or more, for a writer
  // that isn't running just then. A file can also be left that way, and can have
  // any number of such batches, so a reader that keeps waiting in vain stops
  // sleeping (after 'maxSleeps' in all).
  static constexpr size_t maxWaits  = 200;
  static constexpr size_t maxYields = 100;
  static constexpr size_t maxSleeps = 500;

  size_t sleepsLeft = maxSleeps;

  // the last segment and count of values for which that wait ran out (don't wait for the same again)
  uint64_t waitedRef   = 0;
  uint64_t waitedCount = 0;

  // wait for a writer that is between two segments, false if it has been long enough
  bool awaitSegment(size_t* waits) {
    if ((this->waitedRef == this->limitTailRef && this->waitedCount == this->seenCount) || *waits == maxWaits || (*waits >= maxYields && this->sleepsLeft == 0)) {
      this->waitedRef   = this->limitTailRef;
      this->waitedCount = this->seenCount;
      return false;
    }
    if ((*waits)++ < maxYields) {
      std::this_thread::yield();
    } else {
      --this->sleepsLeft;
      std::this_thread::sleep_for(std::chrono::microseconds(100));
    }
    return true;
  }

  // read bits
  bool getbit() {
    if (PRIV_HCFREGION_UNLIKELY(this->bitIndex == this->segEnd)) {
      return getbitAtEnd();
    }
    ++this->bitsRead;
    return segbit();
  }
  bool segbit() {
    bool bit = (this->seg->bits[this->bitIndex>>3]&(1<<((this->bitIndex)%8))) != 0;
    ++this->bitIndex;
    return bit;
  }

  // read a bit at the end of a segment, or at the end of the bits known to be in this batch
  //
  // a writer puts a bit only once it's settled, so until a batch is flushed
  // (when it's full) the bits in it stop short of the last values. What can
  // always come next for those values is a 1 and then only 0s (the middle of
  // the encoder's range, see cwbitstream), so that's what is read there.
  __attribute__((noinline)) bool getbitAtEnd() {
    if (this->buffer == nullptr) {
      // (a stream can be read without its batch, and then there's only what is in its segments)
      ++this->bitsRead;
      return storedbit(0);
    }
    if (this->bitsRead == this->bitsPut) {
      look();
    }
    size_t at = this->bitsRead++;
    return (at < this->bitsPut) ? storedbit(at) : (at == this->bitsPut);
  }

  // read the bit that was put at a position in this batch (the next one in its segments)
  bool storedbit(size_t at) {
    if (this->bitIndex == csegm::maxBits) {
      if (this->seg->nextRef == 0) {
        // past the last segment, read zeroes rather than follow the null link to the file header
        return false;
      }
      this->seg      = mapCSegment(this->file, this->seg->nextRef);
      this->bitIndex = 0;
      if (this->buffer != nullptr) {
        this->segEnd = static_cast<uint32_t>(std::min<size_t>(csegm::maxBits, this->bitsPut - at));
      }
    }
    return segbit();
  }

  // look at the batch again if values were added to it since the last time
  // (if not, the bits seen then are enough for all of the values in it)
  void look() {
    if (!this->limitKnown || __atomic_load_n(&this->buffer->count, __ATOMIC_ACQUIRE) != this->seenCount) {
      bitLimit(true);
    }
  }

  // the writer has put more bits in this batch
  //
  // if any were read past the end of those before, 'value' has a 1 and 0s in
  // place of them. A decoder only shifts bits into 'value' and takes constants
  // away from it, so the difference that they make to it is just the
  // difference between them (counting the last 'cbits' of them: the rest
  // differ by a multiple of its range)
  void setBitsPut(size_t put) {
    if (put <= this->bitsPut) {
      return;
    }
    size_t end = this->bitsPut;
    this->bitsPut = put;
    this->segEnd  = static_cast<uint32_t>(std::min<size_t>(csegm::maxBits, this->bitIndex + (put - std::min(this->bitsRead, end))));

    if (this->bitsRead > end) {
      size_t       n   = this->bitsRead - end;
      arithn::code was = (n <= arithn::cbits) ? (arithn::code(1) << (n-1)) : 0;
      arithn::code now = 0;
      for (size_t at = end; at < this->bitsRead; ++at) {
        bool bit = (at < put) ? storedbit(at) : (at == put);
        now = ((now << 1) | (bit ? 1 : 0)) & arithn::cmax;
      }
      this->value = (this->value + now - was) & arithn::cmax;
    }
  }

  // the most bits that a decoder can take out of this batch: the bits written
  // into its segments and those that the encoder still owes (its 'roll'), plus
  // the decoder's lookahead
  //
  // a decoder takes one bit for each bit that the encoder puts or owes,
  // 'cbits' ahead of it, so a decoder that has taken more than this is
  // decoding bits that were never coded (a value decoded out of them is not
  // one that was stored)
  //
  // the stored 'roll' comes out of the file and nothing in the file bounds it,
  // so it only counts here up to 'maxPendingBits' (one that claims more is
  // left out altogether)
  //
  // the limit is remembered, with the last segment that the walk reached, and
  // 'refresh' walks on from there: a writer may still be appending to this
  // batch, so a limit can be stale by being too low, and a reader has to
  // refresh it before it treats the batch as finished or refuses to read
  // (it can also be too high while a symbol is being stored, so it doesn't say
  // how many values there are: the batch's count does)
  //
  // (a writer built before 'cwbitstream::publish' stores the position, the
  // link and the encoder state in an order that a reader can't follow: what it
  // counted last can be misread if it's read while that writer is running, or
  // after it ran out of space)
  size_t bitLimit(bool refresh = false) {
    if (refresh || !this->limitKnown) {
      // a segment is mapped only while its link is read, and is released again
      // even if the next one can't be mapped
      struct MappedSeg {
        imagefile*       f;
        const cbatchseg* p;
        MappedSeg(imagefile* f, uint64_t ref) : f(f), p(mapCSegment(f, ref)) { }
        ~MappedSeg() { try { unmapFileData(this->f, this->p, sizeof(cbatchseg)); } catch (...) { } }
        MappedSeg(const MappedSeg&) = delete;
        MappedSeg& operator=(const MappedSeg&) = delete;
      };

      if (this->limitTailRef == 0) {
        this->limitTailRef  = this->buffer->headBitBuffer;
        this->limitFullSegs = 0;
      }

      // (before the rest: what is read after a count is enough for that many values)
      this->seenCount = __atomic_load_n(&this->buffer->count, __ATOMIC_ACQUIRE);

      size_t waits = 0;
      while (true) {
        MappedSeg s(this->file, this->limitTailRef);

        uint64_t next = __atomic_load_n(&s.p->nextRef, __ATOMIC_ACQUIRE);
        if (next == 0) {
          uint32_t position = __atomic_load_n(&this->buffer->bitIndex, __ATOMIC_ACQUIRE);

          // a writer that is between two segments will store the rest shortly
          // (but a writer that ran out of space could stop here too, so don't wait for long)
          if (position >= csegm::maxBits) {
            if (awaitSegment(&waits)) {
              continue;
            }
          } else if (waits > 0) {
            this->sleepsLeft = maxSleeps;
          }

          // the pending bits are stored after the position, and the position
          // after the link to the segment that it's in: if neither of those
          // has changed by now, then these are enough bits for every value counted
          // ('roll' can still be from before the last symbol put here, and then
          //  the limit is too high for a moment, but not too low)
          uint32_t roll = __atomic_load_n(&this->buffer->roll, __ATOMIC_ACQUIRE);
          if (__atomic_load_n(&this->buffer->bitIndex, __ATOMIC_ACQUIRE) != position) {
            continue;
          }
          next = __atomic_load_n(&s.p->nextRef, __ATOMIC_ACQUIRE);
          if (next == 0) {
            size_t put = this->limitFullSegs*csegm::maxBits + std::min<size_t>(position, csegm::maxBits);

            this->limit      = put + ((roll <= maxPendingBits) ? roll : 0) + arithn::cbits;
            this->limitKnown = true;
            setBitsPut(put);
            break;
          }
        }

        // (the walk has to end even if the links don't)
        ensureLinksEndInFile(this->file, this->limitFullSegs + 1, sizeof(cbatchseg), "compressed series segment");
        this->limitTailRef = next;
        ++this->limitFullSegs;
      }
    }
    return this->limit;
  }

  // has the decoder taken more bits than this batch holds?
  // (asked before each value is decoded: what comes after this is not data)
  bool pastEnd() {
    // (if any of the bits taken were past those in the batch, the writer may have put them by now)
    if (this->bitsRead > this->bitsPut && this->buffer != nullptr) {
      look();
    }
    return this->bitsRead > bitLimit() && this->bitsRead > bitLimit(true);
  }

  // how many more bits can the decoder take out of this batch?
  size_t bitsLeft(bool refresh = false) {
    size_t n = bitLimit(refresh);
    return (this->bitsRead < n) ? (n - this->bitsRead) : 0;
  }

  // the most symbols that a decoder can decode for each bit that it takes
  //
  // when it has taken all of the bits that it can, a decoder's range is wider
  // than a fourth of its code space and no wider than all of it, and a symbol
  // that doesn't have its model's whole interval narrows that range by at
  // least one code
  static constexpr size_t maxSymbolsPerBit = (static_cast<size_t>(arithn::cmax)+1) - arithn::cfourth;

  // an array length is always accepted up to this, whatever is left to decode
  // it from: elements of a type with just one value (unit, an enumeration of
  // one name) are coded in no bits at all, so no number of bits bounds how
  // many of them an array can hold (this was the limit on every array before
  // lengths were checked against the bits in their batch)
  static constexpr size_t maxUnboundedArrayLength = 1000000;

  // the longest array that can be decoded out of what is left of this batch
  size_t maxArrayLength(bool refresh = false) {
    return std::max<size_t>(maxUnboundedArrayLength, (bitsLeft(refresh) + 1) * maxSymbolsPerBit);
  }

  // check an array length that was decoded out of this batch
  // (refreshing the limit before refusing it, in case a writer has added to the batch)
  size_t checkedArrayLength(size_t n) {
    if (n > maxArrayLength() && n > maxArrayLength(true)) {
      throw std::runtime_error(
        "Invalid compressed array element count " + hobbes::string::from(n) +
        " with " + hobbes::string::from(bitsLeft()) + " bits left in its batch"
      );
    }
    return n;
  }

  // how many elements to make room for before decoding an array of a checked
  // length 'n': no more than there are bits left in the file to decode them
  // from, which holds all of an array whose elements take a bit or more (the
  // rest of one compressed tighter than that is made room for as it's decoded)
  size_t arrayCapacity(size_t n) {
    return std::min<size_t>(n, bitsLeft() + 1);
  }

  // there are no more batches
  void finish() {
    this->buffer = nullptr;
    this->segEnd = csegm::maxBits;
  }

  void reset(const cbatch* b) {
    this->low      = 0;
    this->high     = arithn::cmax;
    this->value    = 0;
    this->count    = 0;
    this->bitIndex = 0;
    this->bitsRead = 0;
    this->buffer   = b;

    this->limit         = 0;
    this->limitKnown    = false;
    this->limitTailRef  = 0;
    this->limitFullSegs = 0;

    this->seenCount = 0;
    this->bitsPut   = 0;
    this->segEnd    = 0;
    this->waitedRef = 0;

    this->seg      = mapCSegment(this->file, b->headBitBuffer);

    for (arithn::code k = 0; k < arithn::cbits; ++k) {
      // (first, as reading a bit can correct those already in 'value')
      bool bit = getbit();
      this->value = ((this->value << 1) | (bit ? 1 : 0)) & arithn::cmax;
    }
  }

  // (neither 'cinterval' nor 'r' is tested here or in 'svalue', as neither can be 0 and neither product can
  //  wrap: 'cinterval' is from 1 to 2^14 by 'checkActiveFreqs', and the lookup after 'svalue' only finds a
  //  symbol if 'value' is inside the range, which keeps the range from ever being empty -- this is proved
  //  in lean/HobbesCore/ArithRange.lean, 'reach_ok', 'svalue_guard' and 'shift_divisors_ne_zero')
  void shift(arithn::code clow, arithn::code chigh, arithn::code cinterval) {
    arithn::code r = this->high - this->low + 1;

    this->high = this->low + (r * chigh) / cinterval - 1;
    this->low  = this->low + (r * clow)  / cinterval;

    while (true) {
      if (this->high < arithn::chalf) {
        // msb 0
      } else if (this->low >= arithn::chalf) {
        this->low   -= arithn::chalf;
        this->high  -= arithn::chalf;
        this->value -= arithn::chalf;
      } else if (this->low >= arithn::cfourth && this->high < arithn::c3fourth) {
        this->low   -= arithn::cfourth;
        this->high  -= arithn::cfourth;
        this->value -= arithn::cfourth;
      } else {
        break;
      }

      // (first, as reading a bit can correct those already in 'value')
      bool bit = getbit();

      this->low   = ((this->low   << 1) | 0)           & arithn::cmax;
      this->high  = ((this->high  << 1) | 1)           & arithn::cmax;
      this->value = ((this->value << 1) | (bit?1:0))   & arithn::cmax;
    }
  }

  arithn::code svalue(arithn::code cinterval) const {
    arithn::code r = this->high - this->low + 1;
    return ((this->value - this->low + 1) * cinterval - 1) / r;
  }
};

/*******************************************************
 *
 * value modeling : represent and update the probability distribution of a set of values (up to 256)
 *
 *   cumFreqState<S> represents this distribution by cumulative sums of frequencies (greatest to least)
 *   and it can answer queries about what range a symbol falls in, what symbol a point corresponds to,
 *   and these answers will drive the arithmetic encoder/decoder
 *
 *   dmodel0 maintains persisted frequency counts, allows incremental adjustments to frequency counts, and it
 *   decides when to update cumulative frequency statistics -- if we update very frequently (e.g. for each symbol), then
 *   we will get better compression ratios, but at the expense of CPU time
 *
 *******************************************************/

// a model's active frequencies come out of the file when a batch is loaded (or a stored series is resumed)
// a writer only stores them as all 0 or summing to arithn::fmax, and the coder's 32-bit range arithmetic counts on that:
// with a larger (or wrapped) sum the code interval outgrows the coder's range, decoding leaves that range, and an
// "escaped" symbol is read from outside of the symbol set -- so a model that breaks this bound can't be used
inline void checkActiveFreqs(const arithn::freq* activeFreqs, size_t symbolCount) {
  arithn::freq total = 0;
  for (size_t i = 0; i < symbolCount; ++i) {
    if (activeFreqs[i] > arithn::fmax - total) {
      throw std::runtime_error("Corrupt compressed series model, symbol frequencies exceed the coder's range");
    }
    total += activeFreqs[i];
  }
}

template <uint8_t maxSymbol>
  struct cumFreqState {
    using index_t = uint16_t;
    using symbol = uint16_t;

    static constexpr index_t symbolCount = static_cast<index_t>(maxSymbol)+1;
    static constexpr symbol  esc         = static_cast<symbol>(symbolCount);

    typedef symbol       symbols[symbolCount+1];
    typedef index_t      indexes[symbolCount+1];
    typedef arithn::freq cfreqs [symbolCount+1];

    struct CModel {
      index_t count;
      cumFreqState<maxSymbol>::symbols symbols;
      cumFreqState<maxSymbol>::indexes indexes;
      cumFreqState<maxSymbol>::cfreqs  cfreqs;
    };

    static arithn::code interval(const CModel* cm) {
      return cm->cfreqs[cm->count];
    }

    static bool findIndex(const CModel* cm, symbol s, index_t* k) {
      *k = cm->indexes[s];
      return *k < cm->count;
    }

    static bool find(const CModel* cm, symbol s, arithn::code* clow, arithn::code* chigh) {
      index_t i;
      if (findIndex(cm, s, &i)) {
        *clow  = cm->cfreqs[i];
        *chigh = cm->cfreqs[i+1];
        return true;
      }
      return false;
    }

    static void find(const CModel* cm, arithn::code k, symbol* c, arithn::code* low, arithn::code* high) {
      for (index_t i = 0; i < cm->count; ++i) {
        if (k < cm->cfreqs[i+1]) {
          *c    = cm->symbols[i];
          *low  = cm->cfreqs[i];
          *high = cm->cfreqs[i+1];
          return;
        }
      }
      throw std::runtime_error("Corrupt compressed series, code point outside of its model's interval");
    }
  };

template <uint8_t maxSymbol = 0xff>
  struct dmodel0 : public cumFreqState<maxSymbol> {
  public:
    using CFS = cumFreqState<maxSymbol>;
    using index_t = typename CFS::index_t;
    using symbol = typename CFS::symbol;
    using CModel = typename CFS::CModel;

    static constexpr index_t symbolCount = CFS::symbolCount;
    static constexpr symbol  esc         = CFS::esc;

    typedef arithn::freq freqs[symbolCount];
    DEFINE_STRUCT(
      PModel,
      (dmodel0<maxSymbol>::freqs, freqs),
      (dmodel0<maxSymbol>::freqs, activeFreqs),
      (arithn::freq,              c)
    );

    static void init(const PModel& pm, CModel* cm) {
      // don't build coding tables out of frequencies that the coder can't work with
      checkActiveFreqs(pm.activeFreqs, symbolCount);

      // get symbol frequencies in decreasing order
      std::vector<index_t> idxs(static_cast<index_t>(maxSymbol)+1);
      std::iota(idxs.begin(), idxs.end(), 0);
      std::sort(idxs.begin(), idxs.end(),
        [&](index_t i0, index_t i1) {
          if (pm.activeFreqs[i0] > pm.activeFreqs[i1]) {
            return true;
          } else if (pm.activeFreqs[i0] == pm.activeFreqs[i1]) {
            return i0 > i1;
          } else {
            return false;
          }
        }
      );

      // accumulate ordered symbol and cumulative frequency values
      size_t zerosAt = idxs.size();
      cm->count = 0;
      cm->cfreqs[0] = 0;
      for (size_t k = 0; k < idxs.size(); ++k) {
        index_t i = idxs[k];
        if (pm.activeFreqs[i] > 0) {
          cm->symbols[cm->count]                = static_cast<symbol>(i);
          cm->indexes[static_cast<symbol>(i)]   = cm->count;
          cm->cfreqs [cm->count+1]              = cm->cfreqs[cm->count] + pm.activeFreqs[i];
          ++cm->count;
        } else {
          // 0 symbol count means that we don't expect this symbol (or any symbols after)
          zerosAt = k;
          break;
        }
      }

      // include the escape symbol if necessary
      if (cm->count < symbolCount) {
        cm->symbols[cm->count] = esc;
        cm->indexes[esc]       = cm->count;
        cm->cfreqs [cm->count] = (cm->count==0) ? 0 : (cm->cfreqs[cm->count-1]+pm.activeFreqs[cm->symbols[cm->count-1]]);
        ++cm->count;
        cm->cfreqs[cm->count] = cm->cfreqs[cm->count-1]+1;
      } else {
        // no index to map back to for esc, it's gone
        cm->indexes[esc] = cm->count;
      }

      // map all 0-freq symbols to invalid indexes
      for (size_t k = zerosAt; k < idxs.size(); ++k) {
        index_t i = idxs[k];
        cm->indexes[static_cast<symbol>(i)] = cm->count;
      }
    }

    static void add(PModel* pm, CModel* cm, symbol s) {
      if (PRIV_HCFREGION_UNLIKELY(pm->c == arithn::fmax)) {
        memcpy(reinterpret_cast<void*>(pm->activeFreqs), pm->freqs, sizeof(pm->freqs));
        init(*pm, cm);
        pm->c = 0;
        memset(pm->freqs, 0, sizeof(pm->freqs));
      }
      ++pm->freqs[s];
      ++pm->c;
    }
  };

/*******************************************************
 *
 * compress<T> : the main interface for type translation into slog compression data
 *               this is specialized per-type to determine the model for accumulating stats, encoding entropy
 *
 *******************************************************/

template <typename T, typename P = void>
  struct compress {
  };

// nothing compresses to nothing (that's a positive statement)
template <>
  struct compress<unit> {
    using PModel = int;
    using CModel = int;

    static void init(const PModel&, CModel*) { }
    static void write(cwbitstream*, PModel*, CModel*, unit) { }
    static void read(crbitstream*, PModel*, CModel*, unit*) { }
  };

// compressed a fixed set of values, cast to a (possibly larger) type
template <uint8_t maxSym, typename AsSym>
  struct compressFixedSet {
    using M = dmodel0<maxSym>;
    using PModel = typename M::PModel;
    using CModel = typename M::CModel;
    using symbol = typename M::symbol;

    static const arithn::code escRange = static_cast<arithn::code>(maxSym)+1;

    static void init(const PModel& pm, CModel* cm) {
      M::init(pm, cm);
    }

    static void write(cwbitstream* bits, PModel* pm, CModel* cm, AsSym s) {
      auto c = static_cast<uint8_t>(s);

      // a model only has table entries and a coding interval for its own symbols (fewer than 256 for bools and enumeration tags)
      // so a value outside of them has to be refused before it indexes the tables or reaches the coder
      if (static_cast<arithn::code>(c) >= escRange) {
        throw std::runtime_error("Can't compress a value outside of its model's symbol set");
      }

      arithn::code clow, chigh;
      if (M::find(cm, c, &clow, &chigh)) {
        bits->write(clow, chigh, M::interval(cm));
      } else {
        if (M::find(cm, M::esc, &clow, &chigh)) {
          bits->write(clow, chigh, M::interval(cm));
        }
        bits->write(static_cast<arithn::code>(c), static_cast<arithn::code>(c)+1, escRange);
      }
      M::add(pm, cm, c);
    }

    static void read(crbitstream* rbits, PModel* pm, CModel* cm, AsSym* c) {
      symbol s=0;
      arithn::code clow=0, chigh=0;
      M::find(cm, rbits->svalue(M::interval(cm)), &s, &clow, &chigh);
      rbits->shift(clow, chigh, M::interval(cm));

      if (s == M::esc) {
        // check the escaped symbol at its full width, before it's narrowed and used as a table index
        arithn::code nc = rbits->svalue(escRange);
        if (nc >= escRange) {
          throw std::runtime_error("Corrupt compressed series, escaped symbol outside of its symbol set");
        }
        rbits->shift(nc, nc+1, escRange);
        M::add(pm, cm, static_cast<symbol>(nc));
        *c = static_cast<AsSym>(static_cast<uint8_t>(nc));
      } else {
        M::add(pm, cm, s);
        *c = static_cast<AsSym>(static_cast<uint8_t>(s));
      }
    }
  };

// to compress a single byte, use a model of a fixed set of symbols up to 0xff
template <> struct compress<uint8_t> : public compressFixedSet<0xff, uint8_t> { };

// to compress a bool, use a model of a fixed set of symbols up to 0x01
template <> struct compress<bool> : public compressFixedSet<0x01, bool> { };

// to compress a larger number, treat it like a sequence of independent bytes
template <typename T>
  struct compressByteSeq {
    typedef compress<uint8_t>::PModel PModels[sizeof(T)];
    DEFINE_STRUCT(PModel, (compressByteSeq<T>::PModels, pmodels));

    typedef compress<uint8_t>::CModel CModels[sizeof(T)];
    DEFINE_STRUCT(CModel, (compressByteSeq<T>::CModels, cmodels));

    static void init(const PModel& pm, CModel* cm) {
      for (size_t i = 0; i < sizeof(T); ++i) {
        compress<uint8_t>::init(pm.pmodels[i], &cm->cmodels[i]);
      }
    }

    static void write(cwbitstream* bits, PModel* pm, CModel* cm, T x) {
      for (size_t i = 0; i < sizeof(T); ++i) {
        compress<uint8_t>::write(bits, &pm->pmodels[i], &cm->cmodels[i], reinterpret_cast<const uint8_t*>(&x)[i]);
      }
    }

    static void read(crbitstream* rbits, PModel* pm, CModel* cm, T* x) {
      *x = 0;
      for (size_t i = 0; i < sizeof(T); ++i) {
        compress<uint8_t>::read(rbits, &pm->pmodels[i], &cm->cmodels[i], reinterpret_cast<uint8_t*>(x)+i);
      }
    }
  };

template <> struct compress<char>     : public compressByteSeq<char>     { };
template <> struct compress<uint16_t> : public compressByteSeq<uint16_t> { };
template <> struct compress<short>    : public compressByteSeq<short>    { };
template <> struct compress<uint32_t> : public compressByteSeq<uint32_t> { };
template <> struct compress<int>      : public compressByteSeq<int>      { };
template <> struct compress<uint64_t> : public compressByteSeq<uint64_t> { };
template <> struct compress<long>     : public compressByteSeq<long>     { };
template <> struct compress<__int128> : public compressByteSeq<__int128> { };

#if defined(__APPLE__) && defined(__MACH__)
template <> struct compress<int64_t>  : public compressByteSeq<int64_t>  { };
template <> struct compress<size_t> : public compressByteSeq<size_t> { };
#endif

// to compress floating point numbers, treat them like a structure {sign:bool, exp:b, val:nat}
template <typename T, typename Exp, typename Val, Val ExpWidth, Val ValWidth>
  struct compressFloat {
    using CSign = compress<bool>;
    using CExp = compress<Exp>;
    using CVal = compress<Val>;
    using PModel = tuple<typename CSign::PModel, typename CExp::PModel, typename CVal::PModel>;
    using CModel = tuple<typename CSign::CModel, typename CExp::CModel, typename CVal::CModel>;

    static void init(const PModel& pm, CModel* cm) {
      CSign::init(pm.template at<0>(), &cm->template at<0>());
      CExp ::init(pm.template at<1>(), &cm->template at<1>());
      CVal ::init(pm.template at<2>(), &cm->template at<2>());
    }

    static void write(cwbitstream* bits, PModel* pm, CModel* cm, T x) {
      Val hx = *(reinterpret_cast<Val*>(&x));

      CSign::write(bits, &pm->template at<0>(), &cm->template at<0>(), hx>>(ExpWidth+ValWidth));
      CExp ::write(bits, &pm->template at<1>(), &cm->template at<1>(), ((static_cast<Val>(1)<<ExpWidth)-static_cast<Val>(1))&(hx>>ValWidth));
      CVal ::write(bits, &pm->template at<2>(), &cm->template at<2>(), hx&((static_cast<Val>(1)<<ValWidth)-static_cast<Val>(1)));
    }

    static void read(crbitstream* rbits, PModel* pm, CModel* cm, T* x) {
      bool sig;
      Exp  exp;
      Val  val = 0;

      CSign::read(rbits, &pm->template at<0>(), &cm->template at<0>(), &sig);
      CExp ::read(rbits, &pm->template at<1>(), &cm->template at<1>(), &exp);
      CVal ::read(rbits, &pm->template at<2>(), &cm->template at<2>(), &val);

      val |= (static_cast<Val>(sig?1:0)<<(ExpWidth+ValWidth))|(static_cast<Val>(exp)<<ValWidth);
      *x = *(reinterpret_cast<T*>(&val));
    }
  };

// it looks like compression of floats with structure is actually very slow to reduce size (and initially increases size)
// for now, we will just compress them as fixed-length byte sequences
#if 0
template <> struct compress<float>  : public compressFloat< float,  uint8_t, uint32_t,  8, 23> { };
template <> struct compress<double> : public compressFloat<double, uint16_t, uint64_t, 11, 52> { };
#else
template <> struct compress<float>  : public compressByteSeq<float> { };
template <> struct compress<double> : public compressByteSeq<double> { };
#endif

// compress tuples, pairs and structures
template <typename T> struct PModelOf { using type = typename compress<T>::PModel; };
template <typename T> struct CModelOf { using type = typename compress<T>::CModel; };

template <size_t i, size_t n, typename PModel, typename CModel, typename ... Ts>
  struct compressTuple {
    using H = typename nth<i, Ts...>::type;
    using Recurse = compressTuple<i + 1, n, PModel, CModel, Ts...>;

    static void init(const PModel& pm, CModel* cm) {
      compress<H>::init(pm.template at<i>(), &cm->template at<i>());
      Recurse::init(pm, cm);
    }
    static void write(cwbitstream* bits, PModel* pm, CModel* cm, const tuple<Ts...>& x) {
      compress<H>::write(bits, &pm->template at<i>(), &cm->template at<i>(), x.template at<i>());
      Recurse::write(bits, pm, cm, x);
    }
    static void read(crbitstream* bits, PModel* pm, CModel* cm, tuple<Ts...>* x) {
      compress<H>::read(bits, &pm->template at<i>(), &cm->template at<i>(), &x->template at<i>());
      Recurse::read(bits, pm, cm, x);
    }
  };
template <size_t n, typename PModel, typename CModel, typename ... Ts>
  struct compressTuple<n, n, PModel, CModel, Ts...> {
    static void init(const PModel&, CModel*) { }
    static void write(cwbitstream*, PModel*, CModel*, const tuple<Ts...>&) { }
    static void read (crbitstream*, PModel*, CModel*, tuple<Ts...>*)       { }
  };

template <typename ... Fields>
  struct compress<tuple<Fields...>> {
    using PModel = typename fmap<PModelOf, tuple<Fields...>>::type;
    using CModel = typename fmap<CModelOf, tuple<Fields...>>::type;
    using Reflect = compressTuple<0, sizeof...(Fields), PModel, CModel, Fields...>;

    static void init(const PModel& pm, CModel* cm)                                           { Reflect::init(pm, cm); }
    static void write(cwbitstream* bits,  PModel* pm, CModel* cm, const tuple<Fields...>& t) { Reflect::write(bits, pm, cm, t); }
    static void read (crbitstream* rbits, PModel* pm, CModel* cm, tuple<Fields...>* t)       { Reflect::read(rbits, pm, cm, t); }
  };

template <typename U, typename V>
  struct compress<std::pair<U,V>> {
    using T = std::pair<U, V>;
    using TT = tuple<U, V>;
    using PModel = typename compress<TT>::PModel;
    using CModel = typename compress<TT>::CModel;

    static void init(const PModel& pm, CModel* cm)                            { compress<TT>::init(pm, cm); }
    static void write(cwbitstream* bits,  PModel* pm, CModel* cm, const T& t) { compress<TT>::write(bits, pm, cm, *reinterpret_cast<const TT*>(&t)); }
    static void read (crbitstream* rbits, PModel* pm, CModel* cm, T* t)       { compress<TT>::read(rbits, pm, cm,  reinterpret_cast<TT*>(t)); }
  };

template <typename T>
  struct compress<T, typename tbool<T::is_hmeta_struct>::type> {
    using TT = typename T::as_tuple_type;
    using PModel = typename compress<TT>::PModel;
    using CModel = typename compress<TT>::CModel;

    static void init(const PModel& pm, CModel* cm)                            { compress<TT>::init(pm, cm); }
    static void write(cwbitstream* bits,  PModel* pm, CModel* cm, const T& t) { compress<TT>::write(bits, pm, cm, *reinterpret_cast<const TT*>(&t)); }
    static void read (crbitstream* rbits, PModel* pm, CModel* cm, T* t)       { compress<TT>::read(rbits, pm, cm,  reinterpret_cast<TT*>(t)); }
  };

// compress strings and arrays
// these behave like dependent pairs of a size N followed by N values
template <typename T, typename CT>
  struct compressSequence {
    using PModel = std::pair<compress<size_t>::PModel, typename compress<T>::PModel>;
    using CModel = std::pair<compress<size_t>::CModel, typename compress<T>::CModel>;

    static void init(const PModel& pm, CModel* cm) {
      compress<size_t>::init(pm.first,  &cm->first);
      compress<T>     ::init(pm.second, &cm->second);
    }

    static void write(cwbitstream* bits, PModel* pm, CModel* cm, const CT& cs) {
      compress<size_t>::write(bits, &pm->first, &cm->first, cs.size());
      for (const auto& c : cs) {
        compress<T>::write(bits, &pm->second, &cm->second, c);
      }
    }

    static void read(crbitstream* rbits, PModel* pm, CModel* cm, CT* cs) {
      size_t n;
      compress<size_t>::read(rbits, &pm->first, &cm->first, &n);

      // the length is one that the rest of the batch could hold, room is made
      // for no more elements than there are bits left to decode them from (and
      // then for more as they're decoded), and decoding stops with the bits
      n = rbits->checkedArrayLength(n);

      cs->resize(rbits->arrayCapacity(n));
      for (size_t i = 0; i < n; ++i) {
        if (rbits->pastEnd()) {
          cs->resize(i);
          break;
        }
        if (i == cs->size()) {
          cs->resize(std::min<size_t>(n, 2*i + 16));
        }
        compress<T>::read(rbits, &pm->second, &cm->second, &(*cs)[i]);
      }
    }
  };

template <>
  struct compress<std::string> : public compressSequence<char, std::string> { };
template <typename T>
  struct compress<std::vector<T>> : public compressSequence<T, std::vector<T>> { };

// compress enums and variants
// here the enum or variant tag can use the dmodel0 model with a lower max symbol (only as many symbols as there are enum options)
template <size_t C, typename P = void>
  struct compressEnum {
  };
template <size_t C>
  struct compressEnum<C, typename tbool<(C < 256)>::type> : public compressFixedSet<static_cast<uint8_t>(C)-1, uint8_t> {
    using element = uint8_t;
  };

template <typename T>
  struct compress<T, typename tbool<T::is_hmeta_enum>::type> {
    using R = compressEnum<T::ctorCount>;
    using PModel = typename R::PModel;
    using CModel = typename R::CModel;
    using element = typename R::element;

    static void init(const PModel& pm, CModel* cm) {
      R::init(pm, cm);
    }
    static void write(cwbitstream* bits, PModel* pm, CModel* cm, T c) {
      R::write(bits, pm, cm, static_cast<element>(c.value));
    }
    static void read(crbitstream* rbits, PModel* pm, CModel* cm, T* c) {
      element ce = 0;
      R::read(rbits, pm, cm, &ce);
      c->value = static_cast<typename T::Enum>(static_cast<typename T::rep_t>(ce));
    }
  };

template <size_t tag, typename T, typename M>
  struct variantCompressor {
    using PModel = typename M::first_type;
    using CModel = typename M::second_type;

    static void fn(T* p, cwbitstream* bits, PModel* pm, CModel* cm) {
      compress<T>::write(bits, &pm->template at<tag>(), &cm->template at<tag>(), *p);
    }
  };
template <size_t tag, typename T, typename M>
  struct variantDecompressor {
    using PModel = typename M::first_type;
    using CModel = typename M::second_type;

    static void fn(T* p, crbitstream* rbits, PModel* pm, CModel* cm) {
      compress<T>::read(rbits, &pm->template at<tag>(), &cm->template at<tag>(), p);
    }
  };

template <typename ... Ctors>
  struct compress<variant<Ctors...>> {
    using TagC = compressEnum<sizeof...(Ctors)>;
    using TagPModel = typename TagC::PModel;
    using TagCModel = typename TagC::CModel;
    using TagElement = typename TagC::element;

    using PayloadPModel = typename fmap<PModelOf, tuple<Ctors...>>::type;
    using PayloadCModel = typename fmap<CModelOf, tuple<Ctors...>>::type;
    using PayloadReflect = compressTuple<0, sizeof...(Ctors), PayloadPModel, PayloadCModel, Ctors...>;

    using PModel = std::pair<TagPModel, PayloadPModel>;
    using CModel = std::pair<TagCModel, PayloadCModel>;

    using PayloadModels = std::pair<PayloadPModel, PayloadCModel>;

    static void init(const PModel& pm, CModel* cm) {
      TagC::init(pm.first, &cm->first);
      PayloadReflect::init(pm.second, &cm->second);
    }
    static void write(cwbitstream* bits, PModel* pm, CModel* cm, const variant<Ctors...>& t) {
      TagC::write(bits, &pm->first, &cm->first, static_cast<TagElement>(t.unsafeTag()));
      t.template apply<void, variantCompressor, PayloadModels, cwbitstream*, PayloadPModel*, PayloadCModel*>(bits, &pm->second, &cm->second);
    }
    static void read(crbitstream* rbits, PModel* pm, CModel* cm, variant<Ctors...>* t) {
      TagElement tag = 0;
      TagC::read(rbits, &pm->first, &cm->first, &tag);
      // the decoded tag goes in the variant only with the payload it names
      // (see variant::unsafeReset)
      t->unsafeReset(static_cast<uint32_t>(tag));
      variantApp<void, variantDecompressor, PayloadModels, tuple<Ctors...>, crbitstream*, PayloadPModel*, PayloadCModel*>::apply(tag, t->unsafePayload(), rbits, &pm->second, &cm->second);
    }
  };

template <typename T>
  struct compress<T, typename tbool<T::is_hmeta_variant>::type> {
    using VT = typename T::as_variant_type;
    using PModel = typename compress<VT>::PModel;
    using CModel = typename compress<VT>::CModel;

    static void init(const PModel& pm, CModel* cm)                            { compress<VT>::init(pm, cm); }
    static void write(cwbitstream* bits,  PModel* pm, CModel* cm, const T& t) { compress<VT>::write(bits, pm, cm, *reinterpret_cast<const VT*>(&t)); }
    static void read (crbitstream* rbits, PModel* pm, CModel* cm, T* t)       { compress<VT>::read(rbits, pm, cm,  reinterpret_cast<VT*>(t)); }
  };

template <typename T>
  struct compress<T, typename tbool<T::is_hmeta_alias>::type> {
    using RT = typename T::type;
    using PModel = typename compress<RT>::PModel;
    using CModel = typename compress<RT>::CModel;

    static void init(const PModel& pm, CModel* cm)                            { compress<RT>::init(pm, cm); }
    static void write(cwbitstream* bits,  PModel* pm, CModel* cm, const T& t) { compress<RT>::write(bits, pm, cm, *reinterpret_cast<const RT*>(&t)); }
    static void read (crbitstream* rbits, PModel* pm, CModel* cm, T* t)       { compress<RT>::read(rbits, pm, cm,  reinterpret_cast<RT*>(t)); }
  };

/*******************************************************
 *
 * read and write type descriptions for compressed sequences
 * these type descriptions merge the generic types for arithmetic encoding initially
 * and add whatever type information we have accumulated via compress<T>
 *
 *******************************************************/

// describe/analyze compressed sequence types
inline ty::desc storedBitSeqType() {
  ty::desc bt = store<cbatchseg>::storeType();

  if (bt->tid == PRIV_HPPF_TYCTOR_STRUCT) {
    auto* s = reinterpret_cast<ty::Struct*>(bt.get());
    size_t pc = 0;

    for (auto& f : s->fields) {
      if (f.at<0>() == "nextRef") {
        f.at<2>() = ty::fileRef(ty::var("x"));
        ++pc;
      }
    }
    if (pc != 1) {
      throw std::runtime_error("Inconsistency between cbatchseg type definition and type-patch logic");
    }

    return ty::fileRef(ty::recursive("x", bt));
  }

  throw std::runtime_error("Couldn't determine stored bit sequence type");
}

inline ty::desc storedCompressedSeqTypeDef(const ty::desc& t, const ty::desc& model, size_t bufferSize) {
  ty::desc bt = store<cbatch>::storeType();

  if (bt->tid == PRIV_HPPF_TYCTOR_STRUCT) {
    auto* s = reinterpret_cast<ty::Struct*>(bt.get());
    size_t pc = 0;

    for (auto& f : s->fields) {
      if (f.at<0>() == "initModel") {
        f.at<2>() = ty::fileRef(model);
        ++pc;
      } else if (f.at<0>() == "scratchModel") {
        f.at<2>() = ty::fileRef(model);
        ++pc;
      } else if (f.at<0>() == "headBitBuffer") {
        f.at<2>() = storedBitSeqType();
        ++pc;
      }
    }
    if (pc != 3) {
      throw std::runtime_error("Inconsistency between cbatch type definition and type-patch logic");
    }

    return ty::app(
      ty::prim(
        "cseq",
        ty::fn("T", "M", "S",
          ty::fileRef(storedListType(ty::fileRef(bt), sizeof(size_t)))
        )
      ),
      t,
      model,
      ty::nat(bufferSize)
    );
  }

  throw std::runtime_error("Couldn't determine stored compressed sequence type");
}

inline size_t inferCompressedBatchSize(const bytes& bs) {
  ty::desc t = ty::decode(bs);

  if (t->tid == PRIV_HPPF_TYCTOR_TAPP) {
    const auto *ap = reinterpret_cast<const ty::App*>(t.get());

    if (ap->f->tid == PRIV_HPPF_TYCTOR_PRIM && ap->args.size() == 3) {
      if (reinterpret_cast<const ty::Prim*>(ap->f.get())->n == "cseq") {
        if (ap->args[2]->tid == PRIV_HPPF_TYCTOR_SIZE) {
          return reinterpret_cast<const ty::Nat*>(ap->args[2].get())->x;
        }
      }
    }
  }

  throw std::runtime_error("Couldn't analyze stored compressed sequence type");
}

/*******************************************************
 *
 * cwriter / creader : write and read files with compressed series with specific types
 *
 *******************************************************/

// write a compressed series of values
template <typename T>
  class cwseries : public seriesi {
  public:
    using PModel = typename compress<T>::PModel;
    using CModel = typename compress<T>::CModel;

    cwseries(imagefile* f, const std::string& seqname, size_t maxBatchSize) : tdef(ty::elimFileRefs(store<T>::storeType())), f(f), seqname(seqname), batchSize(maxBatchSize), out(f) {
      // determine sequence types
      this->stdef = storedCompressedSeqTypeDef(this->tdef, store<PModel>::storeType(), this->batchSize);

      // allocate space for this sequence and prepare to write
      auto b = this->f->bindings.find(this->seqname);
      if (b == this->f->bindings.end()) {
        // start with a blank initial model
        uint64_t initModelRef = findSpace(this->f, pagetype::data, sizeof(PModel), sizeof(size_t));
        this->scratchModelRef = findSpace(this->f, pagetype::data, sizeof(PModel), sizeof(size_t));
        this->scratchModel    = reinterpret_cast<PModel*>(mapFileData(this->f, this->scratchModelRef, sizeof(PModel)));

        compress<T>::init(*this->scratchModel, &this->scratchModelState);

        // define the sequence and prepare to write to it
        size_t  headNodeRef = findSpace(this->f, pagetype::data, sizeof(size_t), sizeof(size_t));
        auto* headNode    = reinterpret_cast<size_t*>(mapFileData(this->f, headNodeRef, sizeof(size_t)));
        *headNode = this->out.initFresh(initModelRef, this->scratchModelRef);
        addBinding(this->f, this->seqname, ty::encoding(this->stdef), headNodeRef);
        unmapFileData(this->f, headNode, sizeof(size_t));
      } else if (b->second.type != ty::encoding(this->stdef)) {
        throw std::runtime_error("Can't write to sequence " + seqname + " as type '" + ty::show(this->stdef) + "', already defined as type '" + ty::show(ty::decode(b->second.type)) + "'");
      } else {
        // load the head batch and initialize from it
        auto* headNode      = reinterpret_cast<size_t*>(mapFileDataInFile(this->f, b->second.offset, sizeof(size_t), "compressed series root"));
        this->scratchModelRef = this->out.initFromRoot(*headNode, sizeof(PModel));
        this->scratchModel    = reinterpret_cast<PModel*>(mapFileDataInFile(this->f, this->scratchModelRef, sizeof(PModel), "compressed series model"));

        compress<T>::init(*this->scratchModel, &this->scratchModelState);
        unmapFileData(this->f, headNode, sizeof(size_t));
      }
    }
    ~cwseries() = default;
    cwseries(const cwseries<T>&) = delete;
    cwseries<T>& operator=(const cwseries<T>&) = delete;

    const ty::desc&    typeDef()  const override { return this->tdef; }
    const std::string& name()     const { return this->seqname; }
    imagefile*         file()     const { return this->f; }

    void operator()(const T& x) {
      compress<T>::write(&this->out, this->scratchModel, &this->scratchModelState, x);

      // fence data storage and count increment
      std::atomic_thread_fence(std::memory_order_release);
      ++this->out.buffer->count;

      if (this->out.buffer->count >= this->batchSize) {
        this->out.flush();

        // allocate/initialize the model for this bitstream segment (from the terminal state of the scratch model for the previous segment)
        uint64_t newScratchModelRef = findSpace(this->f, pagetype::data, sizeof(PModel), sizeof(size_t));
        auto*  newScratchModel    = reinterpret_cast<PModel*>(mapFileData(this->f, newScratchModelRef, sizeof(PModel)));
        memcpy(reinterpret_cast<void*>(newScratchModel), this->scratchModel, sizeof(PModel));
        unmapFileData(this->f, this->scratchModel, sizeof(PModel));

        this->scratchModel = newScratchModel;
        compress<T>::init(*this->scratchModel, &this->scratchModelState);

        // start a fresh batch whose init model is the final state of the previous batch
        this->out.stepBuffer(this->scratchModelRef, newScratchModelRef);
        this->scratchModelRef = newScratchModelRef;
      }
    }
  private:
    ty::desc tdef;  // the type for a single sequence value
    ty::desc stdef; // the type for the whole sequence

    imagefile*  f;         // the file we're writing into
    std::string seqname;   // the name of this sequence in the file
    size_t      batchSize; // how many records should we write per batch?

    uint64_t scratchModelRef;
    PModel*  scratchModel;
    CModel   scratchModelState;

    cwbitstream out;
  };
class cwriter {
public:
  cwriter(const std::string& fname) : f(openFile(fname, false)) {
  }
  ~cwriter() {
    closeFile(this->f);
    for (const auto& s : this->ss) {
      delete s.second;
    }
  }

  template <typename T>
    cwseries<T>& series(const std::string& n, size_t batchSize = 100000) {
      auto s = this->ss.find(n);
      if (s != this->ss.end()) {
        ty::desc tdesc = ty::elimFileRefs(store<T>::storeType());

        if (s->second->typeDef() == tdesc) {
          return *reinterpret_cast<cwseries<T>*>(s->second);
        } else {
          throw std::runtime_error("Inconsistent usage of '" + n + "' as type " + ty::show(tdesc) + " (but declared as type " + ty::show(s->second->typeDef()) + ")");
        }
      } else {
        auto r = new cwseries<T>(this->f, n, batchSize);
        this->ss[n] = r;
        return *r;
      }
    }

  void signal() {
    seekAbs(this->f, 0);
    write(this->f, static_cast<uint8_t>(0x0d));
  }
private:
  using wseriess = std::map<std::string, seriesi *>;
  imagefile* f;
  wseriess   ss;
};

// read a compressed series of values
template <typename T>
  class crseries : public seriesi {
  public:
    using PModel = typename compress<T>::PModel;
    using CModel = typename compress<T>::CModel;

    crseries(imagefile* f, const std::string& seqname, const binding& b) : tdef(ty::elimFileRefs(store<T>::storeType())), f(f), batchSize(inferCompressedBatchSize(b.type)), readState(f) {
      // determine value and sequence types
      this->stdef = storedCompressedSeqTypeDef(this->tdef, store<PModel>::storeType(), this->batchSize);

      if (!ty::equivModOffset(this->stdef, ty::decode(b.type))) {
        throw std::runtime_error("File defines series '" + seqname + "' with unexpected type\n  expected: " + ty::show(this->stdef) + "\n  actual:   " + ty::show(ty::decode(b.type)));
      }

      // load all nodes, prepare to walk in-order
      auto* n = reinterpret_cast<uint64_t*>(mapFileDataInFile(this->f, b.offset, sizeof(size_t), "compressed series root"));
      loadReadState(*n);
      unmapFileData(this->f, n, sizeof(size_t));
    }
    crseries(imagefile* f, const std::string& seqname) : crseries(f, seqname, loadBinding(f, seqname)) {
    }
    ~crseries() = default;

    const ty::desc& typeDef()  const override { return this->tdef; }
    imagefile*      file()     const { return this->f; }

    bool next(T* x) {
      if (this->readState.buffer) {
        while (this->readState.count >= this->readState.buffer->count) {
          if (!loadNextNode()) {
            return false;
          }
        }

        // the stored count says how many values to expect, the bits in the
        // batch say how many there can be: past them there is nothing to decode
        if (this->readState.pastEnd()) {
          return false;
        }

        compress<T>::read(&this->readState, &this->scratchModel, &this->scratchModelState, x);
        ++this->readState.count;
        return true;
      } else {
        return false;
      }
    }
  private:
    ty::desc tdef;  // the type for a single sequence value
    ty::desc stdef; // the type for the whole sequence

    imagefile* f;
    size_t     batchSize;

    std::queue<uint64_t> batches;
    crbitstream          readState;
    PModel               scratchModel;
    CModel               scratchModelState;

    static const binding& loadBinding(imagefile* f, const std::string& seqname) {
      auto b = f->bindings.find(seqname);
      if (b == f->bindings.end()) {
        throw std::runtime_error("File does not define series '" + seqname + "'");
      }
      return b->second;
    }

    void loadReadState(uint64_t root) {
      // every node is remembered here before any is read, so a node that
      // links back to one already seen would be queued without end
      size_t steps = 0;

      while (root != 0) {
        ensureLinksEndInFile(this->f, ++steps, 3*sizeof(uint64_t), "compressed series node");
        auto* d = reinterpret_cast<uint64_t*>(mapFileDataInFile(this->f, root, 3*sizeof(uint64_t), "compressed series node"));
        if (!isCSeqNode(d)) {
          root = 0;
        } else {
          this->batches.push(d[1]);
          root = d[2];
        }
        unmapFileData(this->f, d, 3*sizeof(size_t));
      }

      loadNextNode();
    }

    bool loadNextNode() {
      // forget the current batch as it is released: mapping the next one can
      // fail, and the reader must not be left holding the one just unmapped
      releaseBatch();

      if (this->batches.size() == 0) {
        return false;
      } else {
        // the batch and its model are at offsets read out of the file, and
        // either can be refused: the reader is then left with no batch rather
        // than with this one and the model of the one before it
        try {
          // load this compressed data segment
          this->readState.reset(mapCBatch(this->f, this->batches.front()));

          // initialize the model for this batch
          const auto* modelState = reinterpret_cast<const uint8_t*>(mapFileDataInFile(this->f, this->readState.buffer->initModel, sizeof(PModel), "compressed series model"));
          memcpy(reinterpret_cast<void*>(&this->scratchModel), modelState, sizeof(PModel));
          unmapFileData(this->f, reinterpret_cast<const void*>(modelState), sizeof(PModel));
          compress<T>::init(this->scratchModel, &this->scratchModelState);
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
        unmapFileData(this->f, reinterpret_cast<const void*>(batch), sizeof(cbatch));
      }
    }
  };
class creader {
public:
  creader(const std::string& fname) : f(openFile(fname, true)) {
  }
  ~creader() {
    closeFile(this->f);
    for (const auto& s : this->ss) {
      delete s.second;
    }
  }

  template <typename T>
    crseries<T>& series(const std::string& name) {
      auto s = this->ss.find(name);
      if (s != this->ss.end()) {
        ty::desc tdesc = ty::elimFileRefs(store<T>::storeType());

        if (s->second->typeDef() == tdesc) {
          return *reinterpret_cast<crseries<T>*>(s->second);
        } else {
          throw std::runtime_error("Inconsistent usage of '" + name + "' as type " + ty::show(tdesc) + " (but declared as type " + ty::show(s->second->typeDef()) + ")");
        }
      } else {
        auto r = new crseries<T>(this->f, name);
        this->ss[name] = r;
        return *r;
      }
    }

    rordering ordering(const std::string& name) {
      return rordering(this->f, name);
    }
private:
  using rseriess = std::map<std::string, seriesi *>;
  imagefile* f;
  rseriess   ss;
};

}}

#endif
