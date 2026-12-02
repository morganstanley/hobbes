
#ifndef HOBBES_DB_CBINDINGS_HPP_INCLUDED
#define HOBBES_DB_CBINDINGS_HPP_INCLUDED

#include <hobbes/eval/cc.H>

#include <hobbes/lang/tyunqualify.H>
#include <hobbes/lang/preds/hasfield.H>
#include <hobbes/db/file.H>
#include <hobbes/cfregion.H>

namespace hobbes {

struct DynDModel0;

class UCWriter {
public:
  UCWriter(writer*, size_t root, size_t batchSize, size_t modelSize);
  void write(DynDModel0* dm, uint8_t c);
  bool step();
  size_t currentInitModel() const;
  uint8_t* currentInitModelData() const;
private:
  size_t   batchSize;
  size_t   modelSize;

  uint64_t scratchModelRef;
  uint8_t* scratchModel;

  fregion::cwbitstream out;
};

// read a compressed series: the reader behind the 'ucReader...' bindings, and
// the checks made on the counts that it takes out of a file
// (declared here so that they can be called, and tested, without compiled code)
class UCReader;
UCReader* makeUCReader(size_t fileRef, size_t node, size_t batchSize);
void      destroyUCReader(UCReader*);

// true at the end of the series, or once the decoder has taken more bits than its batch holds
bool   ucReaderEOF(UCReader*);
// the bits that the decoder can still take out of its batch
size_t ucReaderBitsLeft(UCReader*);

// 'ucArrayLength': refuse a decoded array length that the rest of the batch could not hold
long checkedUCArrayLength(UCReader*, long n);
// 'ucArrayCapacity': the elements to make room for before an array of 'n' elements is decoded
long ucArrayCapacity(UCReader*, long n);
// 'ucSeqLength': the length of a series, refusing stored counts that its file could not hold
long checkedUCSeqLength(long fileRef, long root);
// 'ucBatchSize': the batch size to read a series with (at least 1)
long checkedUCBatchSize(long batchSize);

void initCStorageFileDefs(FieldVerifier*, cc&);

}

#endif

