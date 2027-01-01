/*
 * The group LeanCSeriesCoder: has the model's arithmetic coder
 * (lean/HobbesCore/CSeriesCoder.lean) checked against the coder of compressed
 * series (include/hobbes/cfregion.H).
 *
 * With HOBBES_LEAN_CSERIESCODER naming a file, it makes sequences of symbols
 * (none, a few at random, every symbol, runs, some symbols much more often
 * than others, and sequences long enough for the model to make its table
 * again, twice) for sets of 256, 2 and 5 symbols, and writes each into a
 * storage file as a batch of its own, as cwseries does: with cwbitstream and
 * compressFixedSet, from a blank model, flushed or not. It reads the batch
 * back with crbitstream and writes a line,
 *
 *   S NSYM FLUSHED LOW HIGH ROLL NBITS SYMBOLS BITS BITSREAD DECODED
 *
 * with the encoder state left in the batch, the bits stored (in hex, the
 * bytes of the segments in turn), how many bits the reader took, and the
 * symbols it gave (in hex, as SYMBOLS are; "-" is none).
 *
 * Then it flips a stored bit, or moves the stored position back, has a new
 * reader decode as many symbols as were written, and writes
 *
 *   H F|C PLACE BITSREAD DECODED
 *
 * for the bit at PLACE or the bits cut to PLACE of them (a reader that
 * throws is written with "refused" after what it decoded).
 *
 * 'difftest --cseriescoder' has the model code the same symbols and decode
 * the same bits, and compares.
 */
#include <hobbes/cfregion.H>
#include "test.H"

#include <algorithm>
#include <atomic>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <fstream>
#include <memory>
#include <string>
#include <vector>

#include <unistd.h>

namespace {

using namespace hobbes::fregion;

struct Rnd {
  unsigned int rnd = 24680;

  unsigned int next() {
    this->rnd = this->rnd * 1103515245u + 12345u;
    return (this->rnd >> 16) & 0x7fff;
  }
};

using Syms = std::vector<uint8_t>;

std::string hex(const Syms& bs) {
  static const char* ds = "0123456789abcdef";
  std::string r;
  for (uint8_t b : bs) {
    r += ds[b >> 4];
    r += ds[b & 15];
  }
  return r.empty() ? "-" : r;
}

// a batch of a series of symbols up to maxSym, written as cwseries writes one
template <uint8_t maxSym>
  struct Batch {
    using C = compressFixedSet<maxSym, uint8_t>;

    imagefile*          f;
    cwbitstream         out;
    typename C::PModel* pm;
    typename C::CModel  cm;

    Batch(imagefile* f) : f(f), out(f) {
      uint64_t initRef    = findSpace(f, pagetype::data, sizeof(typename C::PModel), sizeof(size_t));
      uint64_t scratchRef = findSpace(f, pagetype::data, sizeof(typename C::PModel), sizeof(size_t));
      this->pm = reinterpret_cast<typename C::PModel*>(mapFileData(f, scratchRef, sizeof(typename C::PModel)));
      C::init(*this->pm, &this->cm);
      this->out.initFresh(initRef, scratchRef);
    }

    void put(uint8_t c) {
      C::write(&this->out, this->pm, &this->cm, c);
      std::atomic_thread_fence(std::memory_order_release);
      ++this->out.buffer->count;
    }

    // the segments of the batch (once it is written), and the count of bits put in them
    std::vector<cbatchseg*> segs;

    void written() {
      for (uint64_t ref = this->out.buffer->headBitBuffer; ref != 0; ref = this->segs.back()->nextRef) {
        this->segs.push_back(mapCSegment(this->f, ref));
      }
    }
    size_t bitsPut() const {
      return (this->segs.size() - 1) * csegm::maxBits + this->out.buffer->bitIndex;
    }
    Syms bits() const {
      Syms r;
      size_t left = (bitsPut() + 7) / 8;
      for (const cbatchseg* s : this->segs) {
        size_t n = std::min<size_t>(left, csegm::bitsLen);
        r.insert(r.end(), s->bits, s->bits + n);
        left -= n;
      }
      return r;
    }
    void flip(size_t at) {
      this->segs[at / csegm::maxBits]->bits[(at % csegm::maxBits) >> 3] ^= static_cast<uint8_t>(1 << (at & 7));
    }

    // what a new reader makes of the batch: the bits it took, and the symbols
    std::string read(size_t count) const {
      crbitstream rb(this->f);
      Syms        got;
      bool        refused = false;
      try {
        typename C::PModel rpm;
        typename C::CModel rcm;
        rb.reset(this->out.buffer);
        const char* init = mapFileDataInFile(this->f, this->out.buffer->initModel, sizeof(rpm), "compressed series model");
        memcpy(reinterpret_cast<void*>(&rpm), init, sizeof(rpm));
        unmapFileData(this->f, init, sizeof(rpm));
        C::init(rpm, &rcm);
        for (size_t i = 0; i < count; ++i) {
          uint8_t c = 0;
          C::read(&rb, &rpm, &rcm, &c);
          got.push_back(c);
        }
      } catch (std::exception&) {
        refused = true;
      }
      return std::to_string(rb.bitsRead) + " " + hex(got) + (refused ? " refused" : "");
    }
  };

struct Run {
  imagefile*    f;
  std::ofstream out;
  Rnd           rnd;
  size_t        lines   = 0;
  size_t        differ  = 0;
  size_t        changed = 0;

  // the writers are kept until the file is closed
  std::vector<std::shared_ptr<void>> kept;

  template <uint8_t maxSym>
    void sequence(const Syms& syms, bool flushed) {
      auto b = std::make_shared<Batch<maxSym>>(this->f);
      this->kept.push_back(b);
      for (uint8_t c : syms) {
        b->put(c);
      }
      if (flushed) {
        b->out.flush();
      }
      b->written();
      const cbatch* st  = b->out.buffer;
      const size_t  put = b->bitsPut();
      const std::string back = b->read(syms.size());
      this->out << "S " << (static_cast<size_t>(maxSym) + 1) << " " << (flushed ? 1 : 0) << " " << st->low << " " << st->high << " "
                << st->roll << " " << put << " " << hex(syms) << " " << hex(b->bits()) << " " << back << "\n";
      ++this->lines;
      if (back.substr(back.find(' ') + 1) != hex(syms)) {
        ++this->differ;
      }

      // every bit and every length of a short batch, some of a long one
      std::vector<size_t> flips, cuts;
      if (put <= 130) {
        for (size_t i = 0; i < put; ++i) { flips.push_back(i); cuts.push_back(i); }
      } else {
        for (size_t i = 0; i < 2; ++i) { flips.push_back(this->rnd.next() % 24); flips.push_back(this->rnd.next() % put); }
        flips.push_back(put - 1);
        const size_t last = b->out.buffer->bitIndex;
        if (last > 0) {
          cuts.push_back(put - 1);
          cuts.push_back(put - 1 - this->rnd.next() % last);
        }
      }
      for (size_t at : flips) {
        b->flip(at);
        this->out << "H F " << at << " " << b->read(syms.size()) << "\n";
        b->flip(at);
        ++this->changed;
      }
      for (size_t len : cuts) {
        const uint32_t was = b->out.buffer->bitIndex;
        b->out.buffer->bitIndex = static_cast<uint32_t>(was - (put - len));
        this->out << "H C " << len << " " << b->read(syms.size()) << "\n";
        b->out.buffer->bitIndex = was;
        ++this->changed;
      }
    }

  // symbols at random: 'skew' of 0 is all alike, more makes the low ones more frequent
  Syms random(size_t n, unsigned int nsym, unsigned int skew) {
    Syms r;
    for (size_t i = 0; i < n; ++i) {
      unsigned int c = this->rnd.next() % nsym;
      for (unsigned int k = 0; k < skew; ++k) {
        c = std::min(c, this->rnd.next() % nsym);
      }
      r.push_back(static_cast<uint8_t>(c));
    }
    return r;
  }

  template <uint8_t maxSym>
    void sequences(size_t shorts) {
      const unsigned int nsym = static_cast<unsigned int>(maxSym) + 1;
      sequence<maxSym>({}, false);
      sequence<maxSym>({}, true);
      for (size_t i = 0; i < shorts; ++i) {
        sequence<maxSym>(random(1 + this->rnd.next() % (i % 5 == 0 ? 200 : 12), nsym, i % 3), i % 2 == 0);
      }
      // every symbol, in turn and twice
      Syms all;
      for (unsigned int c = 0; c < 2 * nsym; ++c) { all.push_back(static_cast<uint8_t>(c % nsym)); }
      sequence<maxSym>(all, false);
      sequence<maxSym>(all, true);
      // runs
      Syms runs;
      for (unsigned int k = 0; k < 40; ++k) { runs.insert(runs.end(), 1 + this->rnd.next() % 150, static_cast<uint8_t>(this->rnd.next() % nsym)); }
      sequence<maxSym>(runs, false);
      sequence<maxSym>(Syms(3000, static_cast<uint8_t>(nsym - 1)), true);
      // long enough for the model to make its table again, once and twice
      sequence<maxSym>(random(17000, nsym, 0), true);
      sequence<maxSym>(random(34000, nsym, 3), false);
      sequence<maxSym>(Syms(34000, 1), true);
      // a table of some of the symbols, and then the others
      Syms part = random(20000, nsym / 2 + 1, 1);
      Syms rest = random(14000, nsym, 0);
      part.insert(part.end(), rest.begin(), rest.end());
      sequence<maxSym>(part, false);
      // runs over the tables
      Syms longruns;
      while (longruns.size() < 34000) { longruns.insert(longruns.end(), 1 + this->rnd.next() % 3000, static_cast<uint8_t>(this->rnd.next() % nsym)); }
      sequence<maxSym>(longruns, true);
    }
};

}

TEST(LeanCSeriesCoder, Written) {
  const char* path = std::getenv("HOBBES_LEAN_CSERIESCODER");
  if (path == nullptr || *path == '\0') {
    return;
  }
  Run r;
  r.out.open(path);
  EXPECT_TRUE(static_cast<bool>(r.out));

  const std::string real = std::string(path) + ".db";
  unlink(real.c_str());
  r.f = openFile(real, false);
  r.sequences<0xff>(160);
  r.sequences<0x01>(60);
  r.sequences<0x04>(60);
  r.kept.clear();
  closeFile(r.f);
  unlink(real.c_str());

  r.out.close();
  EXPECT_TRUE(static_cast<bool>(r.out));
  // every batch read back as it was written
  EXPECT_EQ(r.differ, static_cast<size_t>(0));
  EXPECT_TRUE(r.lines >= 300);
  EXPECT_TRUE(r.changed >= 3000);
}
