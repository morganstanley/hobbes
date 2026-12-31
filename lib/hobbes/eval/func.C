
#include <hobbes/eval/cc.H>
#include <hobbes/eval/func.H>
#include <hobbes/eval/ctype.H>
#include <hobbes/db/file.H>
#include <hobbes/lang/preds/hasctor/variant.H>

#include <iostream>
#include <map>

using namespace llvm;

namespace hobbes {

#define IOP(opn, mem, aty0, rty) \
  class opn##_op : public op { \
  public: \
    llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr&, const Exprs& es) { \
      llvm::Value* x = c->compile(es[0]); \
      return withContext([&](auto&) { return c->builder()->mem(x, "t"); }); \
    } \
    PolyTypePtr type(typedb&) const { \
      return polytype(prim<rty(aty0)>()); \
    } \
  }

#define BOP(opn, mem, aty0, aty1, rty) \
  class opn##_op : public op { \
  public: \
    llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr&, const Exprs& es) { \
      llvm::Value* left  = c->compile(es[0]); \
      llvm::Value* right = c->compile(es[1]); \
      return withContext([&](auto&) { return c->builder()->mem(left, right, "t"); }); \
    } \
    PolyTypePtr type(typedb&) const { \
      return polytype(prim<rty(aty0,aty1)>()); \
    } \
  }

// an integer division or remainder: the divisor is compared with zero, and
// for a signed type the dividend with the least number when the divisor is
// -1, before the operator is used (jitcc::checkDivisor)
#define DIVOP(opn, mem, ty, isSigned) \
  class opn##_op : public op { \
  public: \
    llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr&, const Exprs& es) { \
      llvm::Value* left  = c->compile(es[0]); \
      llvm::Value* right = c->compile(es[1]); \
      c->checkDivisor(es[1]->la(), left, right, isSigned); \
      return withContext([&](auto&) { return c->builder()->mem(left, right, "t"); }); \
    } \
    PolyTypePtr type(typedb&) const { \
      return polytype(prim<ty(ty,ty)>()); \
    } \
  }

// a shift: the distance is compared with the number of bits of the value
// before the operator is used (jitcc::checkShift)
#define SHIFTOP(opn, mem, ty, isSigned) \
  class opn##_op : public op { \
  public: \
    llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr&, const Exprs& es) { \
      llvm::Value* left  = c->compile(es[0]); \
      llvm::Value* right = c->compile(es[1]); \
      c->checkShift(es[1]->la(), right, isSigned); \
      return withContext([&](auto&) { return c->builder()->mem(left, right, "t"); }); \
    } \
    PolyTypePtr type(typedb&) const { \
      return polytype(prim<ty(ty,ty)>()); \
    } \
  }

#define CASTOP(opn, cflag, inty, outty) \
  class opn##_op : public op { \
  public: \
    llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr&, const Exprs& es) { \
      llvm::Value* e = c->compile(es[0]); \
      return withContext([&](auto&) { return c->builder()->CreateCast(cflag, e, toLLVM(prim<outty>()), "t"); }); \
    } \
    PolyTypePtr type(typedb&) const { \
      return polytype(prim<outty(inty)>()); \
    } \
  }

#define IOP1(opn, mem, a0, inty, outty) \
  class opn##_op : public op { \
  public: \
    llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr&, const Exprs& es) { \
      llvm::Value* x = c->compile(es[0]); \
      return withContext([&](auto&) { return c->builder()->mem(x, a0, "t"); }); \
    } \
    PolyTypePtr type(typedb&) const { \
      return polytype(prim<outty(inty)>()); \
    } \
  }

#define IOP2(opn, mem, a0, a1, inty, outty) \
  class opn##_op : public op { \
  public: \
    llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr&, const Exprs& es) { \
      llvm::Value* x = c->compile(es[0]); \
      return withContext([&](auto&) { return c->builder()->mem(x, a0, a1, "t"); }); \
    } \
    PolyTypePtr type(typedb&) const { \
      return polytype(prim<outty(inty)>()); \
    } \
  }

IOP(not,  CreateNot, bool,          bool);
IOP(bnot, CreateNot, unsigned char, unsigned char);

CASTOP(b2i,   llvm::Instruction::ZExt,   unsigned char, int);
CASTOP(b2l,   llvm::Instruction::ZExt,   unsigned char, long);
CASTOP(i2d,   llvm::Instruction::SIToFP, int,           double);
CASTOP(i2f,   llvm::Instruction::SIToFP, int,           float);
CASTOP(i2l,   llvm::Instruction::SExt,   int,           long);
CASTOP(l2i16, llvm::Instruction::SExt,   long,          int128_t);
CASTOP(l2d,   llvm::Instruction::SIToFP, long,          double);
CASTOP(l2f,   llvm::Instruction::SIToFP, long,          float);
CASTOP(s2i,   llvm::Instruction::SExt,   short,         int);
CASTOP(f2d,   llvm::Instruction::FPExt,  float,         double);

CASTOP(tl2i, llvm::Instruction::Trunc, long, int);
CASTOP(ti162l, llvm::Instruction::Trunc, int128_t, long);
CASTOP(ti2s, llvm::Instruction::Trunc, int,  short);
CASTOP(ti2b, llvm::Instruction::Trunc, int,  unsigned char);
CASTOP(tl2b, llvm::Instruction::Trunc, long, unsigned char);

IOP(sneg,   CreateNeg,  short,    short);
IOP(ineg,   CreateNeg,  int,      int);
IOP(lneg,   CreateNeg,  long,     long);
IOP(i16neg, CreateNeg,  int128_t, int128_t);
IOP(fneg,   CreateFNeg, float,    float);
IOP(dneg,   CreateFNeg, double,   double);

// char is ordered by the value of its byte (0 to 255), which is the order
// std::string, strcmp and memcmp give, so [char] sorts as a C++ string does
BOP(ceq,  CreateICmpEQ,  char, char, bool);
BOP(cneq, CreateICmpNE,  char, char, bool);
BOP(clt,  CreateICmpULT, char, char, bool);
BOP(clte, CreateICmpULE, char, char, bool);
BOP(cgt,  CreateICmpUGT, char, char, bool);
BOP(cgte, CreateICmpUGE, char, char, bool);

BOP(beq,  CreateICmpEQ,  unsigned char, unsigned char, bool);
BOP(bneq, CreateICmpNE,  unsigned char, unsigned char, bool);
BOP(blt,  CreateICmpULT, unsigned char, unsigned char, bool);
BOP(blte, CreateICmpULE, unsigned char, unsigned char, bool);
BOP(bgt,  CreateICmpUGT, unsigned char, unsigned char, bool);
BOP(bgte, CreateICmpUGE, unsigned char, unsigned char, bool);

SHIFTOP(bshl, CreateShl, unsigned char, false);
SHIFTOP(blshr, CreateLShr, unsigned char, false);
SHIFTOP(bashr, CreateAShr, unsigned char, false);
BOP(band,  CreateAnd,  unsigned char, unsigned char, unsigned char);
BOP(bor,   CreateOr,   unsigned char, unsigned char, unsigned char);
BOP(bxor,  CreateXor,  unsigned char, unsigned char, unsigned char);

// char arithmetic is signed, as C++ char arithmetic is on x86-64 and on Apple
// arm64, though char is ordered as unsigned above; this is intended (#829)
BOP(cadd, CreateAdd,  char, char, char);
BOP(csub, CreateSub,  char, char, char);
BOP(cmul, CreateMul,  char, char, char);
DIVOP(cdiv, CreateSDiv, char, true);
DIVOP(crem, CreateSRem, char, true);

BOP(badd, CreateAdd,  unsigned char, unsigned char, unsigned char);
BOP(bsub, CreateSub,  unsigned char, unsigned char, unsigned char);
BOP(bmul, CreateMul,  unsigned char, unsigned char, unsigned char);
DIVOP(bdiv, CreateUDiv, unsigned char, false);
DIVOP(brem, CreateURem, unsigned char, false);

BOP(sadd, CreateAdd,  short, short, short);
BOP(ssub, CreateSub,  short, short, short);
BOP(smul, CreateMul,  short, short, short);
DIVOP(sdiv, CreateSDiv, short, true);
DIVOP(srem, CreateSRem, short, true); // srem = short remainder, SRem = signed remainder

BOP(seq,  CreateICmpEQ,  short, short, bool);
BOP(sneq, CreateICmpNE,  short, short, bool);
BOP(slt,  CreateICmpSLT, short, short, bool);
BOP(slte, CreateICmpSLE, short, short, bool);
BOP(sgt,  CreateICmpSGT, short, short, bool);
BOP(sgte, CreateICmpSGE, short, short, bool);

BOP(iadd, CreateAdd,  int, int, int);
BOP(isub, CreateSub,  int, int, int);
BOP(imul, CreateMul,  int, int, int);
DIVOP(idiv, CreateSDiv, int, true);
DIVOP(irem, CreateSRem, int, true);

SHIFTOP(ishl, CreateShl, int, true);
SHIFTOP(ilshr, CreateLShr, int, true);
SHIFTOP(iashr, CreateAShr, int, true);
BOP(iand,  CreateAnd,  int, int, int);
BOP(ior,   CreateOr,   int, int, int);
BOP(ixor,  CreateXor,  int, int, int);

BOP(ieq,  CreateICmpEQ,  int, int, bool);
BOP(ineq, CreateICmpNE,  int, int, bool);
BOP(ilt,  CreateICmpSLT, int, int, bool);
BOP(ilte, CreateICmpSLE, int, int, bool);
BOP(igt,  CreateICmpSGT, int, int, bool);
BOP(igte, CreateICmpSGE, int, int, bool);

BOP(ladd, CreateAdd,  long, long, long);
BOP(lsub, CreateSub,  long, long, long);
BOP(lmul, CreateMul,  long, long, long);
DIVOP(ldiv, CreateSDiv, long, true);
DIVOP(lrem, CreateSRem, long, true);

SHIFTOP(lshl, CreateShl, long, true);
SHIFTOP(llshr, CreateLShr, long, true);
SHIFTOP(lashr, CreateAShr, long, true);
BOP(land,  CreateAnd,  long, long, long);
BOP(lor,   CreateOr,   long, long, long);
BOP(lxor,  CreateXor,  long, long, long);

BOP(leq,  CreateICmpEQ,  long, long, bool);
BOP(lneq, CreateICmpNE,  long, long, bool);
BOP(llt,  CreateICmpSLT, long, long, bool);
BOP(llte, CreateICmpSLE, long, long, bool);
BOP(lgt,  CreateICmpSGT, long, long, bool);
BOP(lgte, CreateICmpSGE, long, long, bool);

BOP(i16add, CreateAdd,  int128_t, int128_t, int128_t);
BOP(i16sub, CreateSub,  int128_t, int128_t, int128_t);
BOP(i16mul, CreateMul,  int128_t, int128_t, int128_t);
DIVOP(i16div, CreateSDiv, int128_t, true);
DIVOP(i16rem, CreateSRem, int128_t, true);

SHIFTOP(i16shl, CreateShl, int128_t, true);
SHIFTOP(i16lshr, CreateLShr, int128_t, true);
SHIFTOP(i16ashr, CreateAShr, int128_t, true);
BOP(i16and, CreateAnd, int128_t, int128_t, int128_t);
BOP(i16or, CreateOr, int128_t, int128_t, int128_t);
BOP(i16xor, CreateXor, int128_t, int128_t, int128_t);

BOP(i16eq,  CreateICmpEQ,  int128_t, int128_t, bool);
BOP(i16neq, CreateICmpNE,  int128_t, int128_t, bool);
BOP(i16lt,  CreateICmpSLT, int128_t, int128_t, bool);
BOP(i16lte, CreateICmpSLE, int128_t, int128_t, bool);
BOP(i16gt,  CreateICmpSGT, int128_t, int128_t, bool);
BOP(i16gte, CreateICmpSGE, int128_t, int128_t, bool);

BOP(fadd, CreateFAdd, float, float, float);
BOP(fsub, CreateFSub, float, float, float);
BOP(fmul, CreateFMul, float, float, float);
BOP(fdiv, CreateFDiv, float, float, float);

BOP(feq,  CreateFCmpOEQ, float, float, bool);
BOP(fneq, CreateFCmpONE, float, float, bool);
BOP(flt,  CreateFCmpOLT, float, float, bool);
BOP(flte, CreateFCmpOLE, float, float, bool);
BOP(fgt,  CreateFCmpOGT, float, float, bool);
BOP(fgte, CreateFCmpOGE, float, float, bool);

BOP(dadd, CreateFAdd, double, double, double);
BOP(dsub, CreateFSub, double, double, double);
BOP(dmul, CreateFMul, double, double, double);
BOP(ddiv, CreateFDiv, double, double, double);

BOP(deq,  CreateFCmpOEQ, double, double, bool);
BOP(dneq, CreateFCmpONE, double, double, bool);
BOP(dlt,  CreateFCmpOLT, double, double, bool);
BOP(dlte, CreateFCmpOLE, double, double, bool);
BOP(dgt,  CreateFCmpOGT, double, double, bool);
BOP(dgte, CreateFCmpOGE, double, double, bool);

// inline conditional
class ifexp : public op {
public:
  llvm::Value* apply(jitcc* c, const MonoTypes& tys, const MonoTypePtr&, const Exprs& es) override {
    return withContext([&](llvm::LLVMContext& ctx) -> llvm::Value* {
      llvm::Function* thisFn = c->builder()->GetInsertBlock()->getParent();
      llvm::Value*    cond   = c->compile(es[0]);

      // for a condition, we need a 'then' branch, an 'else' branch, and a 'merge' block joining the two
      llvm::BasicBlock* thenBlock  = llvm::BasicBlock::Create(ctx, "then", thisFn);
      llvm::BasicBlock* elseBlock  = llvm::BasicBlock::Create(ctx, "else");
      llvm::BasicBlock* mergeBlock = llvm::BasicBlock::Create(ctx, "ifmerge");

      // compile 'then' branch flowing to 'merge' block
      c->builder()->CreateCondBr(cond, thenBlock, elseBlock);
      c->builder()->SetInsertPoint(thenBlock);

      llvm::Value* thenExp = c->compile(es[1]);
      c->builder()->CreateBr(mergeBlock);
      thenBlock = c->builder()->GetInsertBlock(); // reset block pointer, in case compiling 'then' expression changed the active block

      // compile the 'else' branch
#if LLVM_VERSION_MAJOR < 16
      thisFn->getBasicBlockList().push_back(elseBlock);
#else
      thisFn->insert(thisFn->end(), elseBlock);
#endif
      c->builder()->SetInsertPoint(elseBlock);

      llvm::Value* elseExp = c->compile(es[2]);
      c->builder()->CreateBr(mergeBlock);
      elseBlock = c->builder()->GetInsertBlock(); // reset block pointer, in case compiling 'else' expression changed the active block

      // finally, merge blocks
#if LLVM_VERSION_MAJOR < 16
      thisFn->getBasicBlockList().push_back(mergeBlock);
#else
      thisFn->insert(thisFn->end(), mergeBlock);
#endif
      c->builder()->SetInsertPoint(mergeBlock);

      // and the final value is the phi merge of the two possible branches
      //   (unless we're returning unit)
      if (isUnit(tys[1])) {
        return cvalue(true);
      } else {
        llvm::PHINode* pn = c->builder()->CreatePHI(toLLVM(tys[1], true), 2);
        pn->addIncoming(thenExp, thenBlock);
        pn->addIncoming(elseExp, elseBlock);

        return pn;
      }
    });
  }

  PolyTypePtr type(typedb&) const override {
    static MonoTypePtr tg0(TGen::make(0));
    static PolyTypePtr ifty(new PolyType(1, qualtype(Func::make(tuplety(list(MonoTypePtr(Prim::make("bool")), tg0, tg0)), tg0))));
    return ifty;
  }
};

// array-length lookup
class alenexp : public op {
public:
  llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr&, const Exprs& es) override {
    return withContext([c, &es](auto&) {
      llvm::Value* arr = c->compile(es[0]);
#if LLVM_VERSION_MAJOR >= 18
      llvm::Value* v = structOffset(c->builder(), varArrayType(boolType()), arr, 0);
      return c->builder()->CreateLoad(longType(), v, false, "at");
#elif LLVM_VERSION_MAJOR >= 16
      llvm::Value* v = structOffset(c->builder(), arr, 0);
      return c->builder()->CreateLoad(longType(), v, false, "at");
#else
      return c->builder()->CreateLoad(structOffset(c->builder(), arr, 0), false, "at");
#endif
    });
  }

  PolyTypePtr type(typedb&) const override {
    static MonoTypePtr tg0(TGen::make(0));
    static MonoTypePtr tlong(Prim::make("long"));
    static PolyTypePtr alenty(new PolyType(1, qualtype(Func::make(tuplety(list(MonoTypePtr(Array::make(tg0)))), tlong))));

    return alenty;
  }
};

// array concatenation
class aconcatexp : public op {
public:
  llvm::Value* apply(jitcc* c, const MonoTypes& tys, const MonoTypePtr&, const Exprs& es) override {
    auto* aty = is<Array>(tys[0]);
    if (aty == nullptr) {
      throw annotated_error(*es[0], "Internal compiler error -- can't make array out of non-array type: " + show(tys[0]));
    }

    return withContext([&](auto&) {
#if LLVM_VERSION_MAJOR >= 18
      llvm::Type* varrTy = varArrayType(toLLVM(aty->type(), is<OpaquePtr>(aty->type()) || is<Func>(aty->type())));
      llvm::Type* elemArrTy = arrayType(toLLVM(aty->type(), is<OpaquePtr>(aty->type()) || is<Func>(aty->type())), 1);
#endif

      llvm::Value* a0 = c->compile(es[0]);
#if LLVM_VERSION_MAJOR >= 18
      llvm::Value* a00 = structOffset(c->builder(), varrTy, a0, 0);
      llvm::Value* c0 = c->builder()->CreateLoad(longType(), a00);
      llvm::Value* d0 = structOffset(c->builder(), varrTy, a0, 1);
#elif LLVM_VERSION_MAJOR >= 16
      llvm::Value* a00 = structOffset(c->builder(), a0, 0);
      llvm::Value* c0 = c->builder()->CreateLoad(longType(), a00);
      llvm::Value* d0 = structOffset(c->builder(), a0, 1);
#else
      llvm::Value* a00 = structOffset(c->builder(), a0, 0);
      llvm::Value* c0 = c->builder()->CreateLoad(a00);
      llvm::Value* d0 = structOffset(c->builder(), a0, 1);
#endif
      llvm::Value* a1 = c->compile(es[1]);
#if LLVM_VERSION_MAJOR >= 18
      llvm::Value* a10 = structOffset(c->builder(), varrTy, a1, 0);
      llvm::Value* c1 = c->builder()->CreateLoad(longType(), a10);
      llvm::Value* d1 = structOffset(c->builder(), varrTy, a1, 1);
#elif LLVM_VERSION_MAJOR >= 16
      llvm::Value* a10 = structOffset(c->builder(), a1, 0);
      llvm::Value* c1 = c->builder()->CreateLoad(longType(), a10);
      llvm::Value* d1 = structOffset(c->builder(), a1, 1);
#else
      llvm::Value* a10 = structOffset(c->builder(), a1, 0);
      llvm::Value* c1 = c->builder()->CreateLoad(a10);
      llvm::Value* d1 = structOffset(c->builder(), a1, 1);
#endif

      // the number of bytes one element occupies in the result -- the same
      // value the memcopies below use, including the opaque-pointer special
      // case, so the size the allocation is checked against is the size the
      // copy actually writes
      const long elemSize = isUnit(aty->type())
        ? 0
        : (is<OpaquePtr>(aty->type()) ? static_cast<long>(sizeof(void*))
                                      : static_cast<long>(sizeOf(aty->type())));

      // c0 and c1 are the operands' own length headers, which an array loaded
      // from a crafted db file (or set with unsafeSetLength) controls, so the
      // sum and the byte product can each wrap -- an undersized allocation
      // whose header still claims the huge length, then an OOB memcopy
      // (STRFR-433969). Compute the byte size in a helper that refuses to
      // wrap; the aclen add below is safe once it has, since the helper has
      // already rejected a sum that would overflow.
      llvm::Function* szf = c->lookupFunction(".checkedArrayConcatByteSize");
      if (szf == nullptr) { throw std::runtime_error("Internal compiler error -- no array size checker defined."); }
      llvm::Value* mlen = fncall(c->builder(), szf, szf->getFunctionType(),
        list<llvm::Value*>(c0, c1, cvalue(elemSize)));

      llvm::Value* aclen = c->builder()->CreateAdd(c0, c1);

      llvm::Value* cmdata = c->compileAllocStmt(mlen, cvalue(std::max<long>(sizeof(long), alignment(aty->type()))), toLLVM(tys[0]));
#if LLVM_VERSION_MAJOR >= 18
      c->builder()->CreateStore(aclen, structOffset(c->builder(), varrTy, cmdata, 0));
#else
      c->builder()->CreateStore(aclen, structOffset(c->builder(), cmdata, 0));
#endif

      if (!isUnit(aty->type())) {
        // elemSize computed above -- opaque pointers are stored as pointers
        // within arrays, and the allocation was sized with this same value
#if LLVM_VERSION_MAJOR >= 18
        llvm::Value* od = structOffset(c->builder(), varrTy, cmdata, 1);
        memCopy(c->builder(), offset(c->builder(), elemArrTy, od, 0), 8, d0, 8, c->builder()->CreateMul(c0, cvalue(elemSize)));
        memCopy(c->builder(), offset(c->builder(), elemArrTy, od, c0), 8, d1, 8, c->builder()->CreateMul(c1, cvalue(elemSize)));
#else
        llvm::Value* od = structOffset(c->builder(), cmdata, 1);
        memCopy(c->builder(), offset(c->builder(), od, 0), 8, d0, 8, c->builder()->CreateMul(c0, cvalue(elemSize)));
        memCopy(c->builder(), offset(c->builder(), od, c0), 8, d1, 8, c->builder()->CreateMul(c1, cvalue(elemSize)));
#endif
      }
      return cmdata;
    });
  }

  PolyTypePtr type(typedb&) const override {
    static MonoTypePtr tg0(TGen::make(0));
    static MonoTypePtr earr(Array::make(tg0));
    static PolyTypePtr fty(new PolyType(1, qualtype(Func::make(tuplety(list(earr,earr)), earr))));

    return fty;
  }
};

// unsafe set array length
class asetlen : public op {
  llvm::Value* apply(jitcc* c, const MonoTypes& tys, const MonoTypePtr&, const Exprs& es) override {
    auto* aty = is<Array>(tys[0]);
    if (aty == nullptr) {
      throw annotated_error(*es[0], "Internal compiler error -- can't make array out of non-array type: " + show(tys[0]));
    }

    llvm::Value* av = c->compile(es[0]);
    llvm::Value* nc = c->compile(es[1]);
#if LLVM_VERSION_MAJOR >= 18
    withContext([&](auto&) { c->builder()->CreateStore(nc, structOffset(c->builder(), varArrayType(boolType()), av, 0)); });
#else
    withContext([&](auto&) { c->builder()->CreateStore(nc, structOffset(c->builder(), av, 0)); });
#endif
    return cvalue(true);
  }

  PolyTypePtr type(typedb&) const override {
    return polytype(1, qualtype(functy(list(arrayty(tgen(0)), primty("long")), primty("unit"))));
  }
};

// static-length array length lookup
class salenexp : public op {
  llvm::Value* apply(jitcc*, const MonoTypes& tys, const MonoTypePtr&, const Exprs& es) override {
    const FixedArray* aty = is<FixedArray>(tys[0]);
    if (aty == nullptr) { throw annotated_error(*es[0], "Cannot determine length, not a fixed-length array: " + show(tys[0])); }

    return cvalue(aty->requireLength());
  }

  PolyTypePtr type(typedb&) const override {
    static MonoTypePtr tg0(TGen::make(0));
    static MonoTypePtr tg1(TGen::make(1));
    static MonoTypePtr tlong(Prim::make("long"));
    static PolyTypePtr alenty(new PolyType(2, qualtype(Func::make(tuplety(list(MonoTypePtr(FixedArray::make(tg0, tg1)))), tlong))));

    return alenty;
  }
};

// static-length array element lookup
class saelem : public op {
  llvm::Value* apply(jitcc* c, const MonoTypes& tys, const MonoTypePtr& rty, const Exprs& es) override {
    const FixedArray* aty = is<FixedArray>(tys[0]);
    if (aty == nullptr) { throw annotated_error(*es[0], "Cannot index element, not a fixed-length array: " + show(tys[0])); }

    // the index is compared with the length the array's type gives, as the index of
    // an array of type [a] is compared with the length it carries (jitcc::checkIndex)
    llvm::Value* ar = c->compile(es[0]);
    llvm::Value* ix = c->compile(es[1]);
    c->checkIndex(es[1]->la(), ix, cvalue(aty->requireLength()));

    if (isUnit(rty)) {
      return cvalue(true);
    }

    // an array of no size is a unit: there is no address to index from (nor a valid index),
    // but code that is written for arrays of any length still has to compile
    if (isUnit(tys[0])) {
      return withContext([&](auto&) -> llvm::Value* {
        return llvm::Constant::getNullValue(toLLVM(rty, true));
      });
    }

    return withContext([&](auto&) -> llvm::Value* {
#if LLVM_VERSION_MAJOR >= 18
      // For GEP element type, don't wrap in pointer (which becomes opaque 'ptr' = 8-byte stride).
      // Only use pointer representation for types actually stored as pointers in arrays.
      bool isElemPtr = (is<OpaquePtr>(rty) != nullptr) || (is<Func>(rty) != nullptr);
      llvm::Type* elemLLTy = toLLVM(rty, isElemPtr);
      llvm::Value* p = offset(c->builder(), elemLLTy, ar, ix);
#else
#if LLVM_VERSION_MAJOR >= 16
      llvm::Type* elemLLTy = toLLVM(rty, true);
#endif
      llvm::Value* p = offset(c->builder(), ar, 0, ix);
#endif

      if (isLargeType(rty)) {
        return p;
      } else {
#if LLVM_VERSION_MAJOR < 16
        return c->builder()->CreateLoad(p, false);
#else
        return c->builder()->CreateLoad(elemLLTy, p, false);
#endif
      }
    });
  }

  PolyTypePtr type(typedb&) const override {
    static MonoTypePtr tg0(TGen::make(0));
    static MonoTypePtr tg1(TGen::make(1));
    static MonoTypePtr tlong(Prim::make("long"));
    static PolyTypePtr aelemty(new PolyType(2, qualtype(Func::make(tuplety(list(MonoTypePtr(FixedArray::make(tg0, tg1)), tlong)), tg0))));
    return aelemty;
  }
};

// copy contents of a variable-length array to a static-length array
class saacopy : public op {
  llvm::Value* apply(jitcc* c, const MonoTypes& tys, const MonoTypePtr&, const Exprs& es) override {
    const FixedArray* aty = is<FixedArray>(tys[0]);
    if (aty == nullptr) { throw annotated_error(*es[0], "Cannot determine length, not a fixed-length array: " + show(tys[0])); }

    llvm::Value* farr = c->compile(es[0]);

    llvm::Value* varr = c->compile(es[1]);
    llvm::Value* len  = c->compile(es[2]);

    // the number of elements to copy is compared with the length the fixed-length array's
    // type gives and with the length the other array carries: neither is read or written
    // past its end (jitcc::checkCount, and nothing is compared where indexes are not)
    c->checkCount(es[2]->la(), len, cvalue(aty->requireLength()));
    if (c->checkArrayBounds()) {
      llvm::Value* vlen = withContext([&](auto&) -> llvm::Value* {
#if LLVM_VERSION_MAJOR >= 18
        return c->builder()->CreateLoad(longType(), structOffset(c->builder(), varArrayType(boolType()), varr, 0), false, "alen");
#elif LLVM_VERSION_MAJOR >= 16
        return c->builder()->CreateLoad(longType(), structOffset(c->builder(), varr, 0), false, "alen");
#else
        return c->builder()->CreateLoad(structOffset(c->builder(), varr, 0), false, "alen");
#endif
      });
      c->checkCount(es[2]->la(), len, vlen);
    }

    // (an array of no size is a unit, with no address to copy to)
    if (isUnit(tys[0])) {
      return cvalue(true);
    }

    withContext([&](auto&) {
#if LLVM_VERSION_MAJOR >= 18
      llvm::Value* vard = structOffset(c->builder(), varArrayType(boolType()), varr, 1); // get the var-length array's 'data' pointer
#else
      llvm::Value* vard = structOffset(c->builder(), varr, 1); // get the var-length array's 'data' pointer
#endif

      llvm::Value* lenb = c->builder()->CreateMul(len, cvalue(static_cast<long>(sizeOf(aty->type()))));

      memCopy(c->builder(), farr, 8, vard, 8, lenb);
    });
    return cvalue(true);
  }

  PolyTypePtr type(typedb&) const override {
    static MonoTypePtr tg0 (TGen::make(0));
    static MonoTypePtr tg1 (TGen::make(1));
    static MonoTypePtr faty(FixedArray::make(tg0, tg1));
    static MonoTypePtr vaty(Array::make(tg0));
    static MonoTypePtr lty (Prim::make("long"));
    static MonoTypePtr rty (Prim::make("unit"));
    static PolyTypePtr fty(new PolyType(2, qualtype(Func::make(tuplety(list(faty, vaty, lty)), rty))));
    return fty;
  }
};

// generic contextless function application
class applyCFn : public op {
public:
  llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr& rty, const Exprs& es) override {
    if (const MkRecord* args = is<MkRecord>(es[1])) {
      return c->compile(fncall(es[0], exprs(args->fields()), es[0]->la()));
    } else {
      std::string   tn   = freshName();
      const Record* cfty = is<Record>(requireMonotype(es[1]->type()));

      if (cfty == nullptr) {
        throw annotated_error(*es[1], "Internal error, misapplication of low-level function application.");
      }

      ExprPtr tupv(new Var(tn, es[1]->la()));
      tupv->type(es[1]->type());

      Exprs argv;
      for (const auto &m : cfty->members()) {
        ExprPtr aprj(new Proj(tupv, m.field, tupv->la()));
        aprj->type(qualtype(m.type));
        argv.push_back(aprj);
      }

      ExprPtr tfexp(new Let(tn, es[1], fncall(es[0], argv, es[0]->la()), es[0]->la()));
      tfexp->type(qualtype(rty));

      return c->compile(tfexp);
    }
  }

  PolyTypePtr type(typedb&) const override {
    static MonoTypePtr tg0(TGen::make(0));
    static MonoTypePtr tg1(TGen::make(1));
    static MonoTypePtr tf(Func::make(tg0, tg1));
    static MonoTypePtr apt(Func::make(tuplety(list(tf, tg0)), tg1));
    static PolyTypePtr appt(new PolyType(2, qualtype(apt)));
    return appt;
  }
};

// identity transform -- do nothing
class idexp : public op {
public:
  llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr&, const Exprs& es) override {
    return c->compile(es[0]);
  }

  PolyTypePtr type(typedb&) const override {
    static MonoTypePtr tg0(TGen::make(0));
    static PolyTypePtr idty(new PolyType(1, qualtype(Func::make(tuplety(list(tg0)), tg0))));
    return idty;
  }
};

// identity transform, with (unsafe) bit cast
class castexp : public op {
public:
  llvm::Value* apply(jitcc* c, const MonoTypes& tys, const MonoTypePtr& rty, const Exprs& es) override {
    llvm::Value* r = c->compile(es[0]);
    if (isUnit(rty)) {
      return cvalue(true);
    } else if (isUnit(tys[0])) {
      // unit carries no bits to reinterpret (unsafeCast(())::t names a 't' only for its type),
      // so make a zero 't' rather than bitcast the unit placeholder to it
      return withContext([&](auto&) -> llvm::Value* {
        llvm::Type* ty = toLLVM(rty, true);
        if (ty->isVoidTy()) {
          // 't' lowers to nothing, as unit does
          return cvalue(true);
        } else if (!ty->isFirstClassType() || ty->isLabelTy() || ty->isMetadataTy()) {
          // LLVM has no zero value for these (getNullValue can't be asked for one)
          throw annotated_error(*es[0], "Cannot cast () to " + show(rty) + ", it has no zero value");
        }
        return llvm::Constant::getNullValue(ty);
      });
    } else {
      return withContext([&](auto&) {
        llvm::Type* ty = toLLVM(rty, true);
        if (!llvm::CastInst::castIsValid(llvm::Instruction::BitCast, r, ty)) {
          throw annotated_error(*es[0], "Cannot cast " + show(tys[0]) + " to " + show(rty) + ", their representations differ");
        }
        return c->builder()->CreateBitCast(r, ty);
      });
    }
  }

  PolyTypePtr type(typedb&) const override {
    static MonoTypePtr tg0(TGen::make(0));
    static MonoTypePtr tg1(TGen::make(1));
    static PolyTypePtr idty(new PolyType(2, qualtype(Func::make(tuplety(list(tg0)), tg1))));
    return idty;
  }
};

// allocate fresh values / primitives
class newPrimfn : public op {
public:
  newPrimfn(bool zeroMem = false) : zeroMem(zeroMem) {
  }

  llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr& rty, const Exprs&) override {
    if (isUnit(rty)) {
      return cvalue(true);
    } else if (!hasPointerRep(rty)) {
      return withContext([&](auto&) {
        llvm::Type* valTy = toLLVM(rty, true);
#if LLVM_VERSION_MAJOR < 16
        return c->builder()->CreateLoad(c->compileAllocStmt(sizeOf(rty), alignment(rty), ptrType(valTy), this->zeroMem));
#else
        llvm::Value* tmp = c->compileAllocStmt(sizeOf(rty), alignment(rty), ptrType(valTy), this->zeroMem);
        return c->builder()->CreateLoad(valTy, tmp);
#endif
      });
    } else {
      return c->compileAllocStmt(sizeOf(rty), alignment(rty), toLLVM(rty, true), this->zeroMem);
    }
  }

  PolyTypePtr type(typedb&) const override {
    static MonoTypePtr tg0(TGen::make(0));
    static PolyTypePtr npty(new PolyType(1, qualtype(Func::make(tuplety(list(prim<void>())), tg0))));
    return npty;
  }
private:
  bool zeroMem;
};

class newArrayfn : public op {
public:
  newArrayfn(bool zeroMem = false) : zeroMem(zeroMem) {
  }

  llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr& rty, const Exprs& es) override {
    const Array* aty = is<Array>(rty);
    if (aty == nullptr) {
      throw annotated_error(*es[0], "Invalid usage, newArray called for non-array type");
    }

    llvm::Value* aclen  = c->compile(es[0]);

    // the length is an ordinary runtime long, so it can be negative or large
    // enough that the product wraps; either gives a small allocation with the
    // full claimed length written into the header, and every later index then
    // runs off the buffer. Hand the arithmetic to a checker that can refuse it
    // instead of doing it inline, where a wrapped product looks like a small
    // one (STRFR-433921).
    llvm::Function* szf = c->lookupFunction(".checkedArrayByteSize");
    if (szf == nullptr) { throw std::runtime_error("Internal compiler error -- no array size checker defined."); }

    llvm::Value* mlen   = withContext([&](auto&) -> llvm::Value* {
      return fncall(c->builder(), szf, szf->getFunctionType(),
                    list<llvm::Value*>(aclen, cvalue(static_cast<long>(sizeOf(aty->type())))));
    });
    llvm::Value* cmdata = c->compileAllocStmt(mlen, cvalue(std::max<long>(sizeof(long), alignment(aty->type()))), toLLVM(rty), this->zeroMem);
#if LLVM_VERSION_MAJOR >= 18
    withContext([&](auto&) { c->builder()->CreateStore(aclen, structOffset(c->builder(), varArrayType(boolType()), cmdata, 0)); });
#else
    withContext([&](auto&) { c->builder()->CreateStore(aclen, structOffset(c->builder(), cmdata, 0)); });
#endif

    return cmdata;
  }

  PolyTypePtr type(typedb&) const override {
    static MonoTypePtr tg0(TGen::make(0));
    static MonoTypePtr tlng = prim<long>();
    static PolyTypePtr npty(new PolyType(1, qualtype(Func::make(tuplety(list(tlng)), arrayty(tg0)))));
    return npty;
  }
private:
  bool zeroMem;
};

// adjust a pointer, through a vtbl or not (this should only wind up being used for witnessing subclass relations)
class adjptr : public op {
public:
  llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr&, const Exprs& es) override {
    llvm::Value* p = c->compile(es[0]);
    llvm::Value* o = c->compile(es[1]);
    return withContext([&](auto&) {
#if LLVM_VERSION_MAJOR < 16
      return c->builder()->CreateGEP(p, o);
#else
      return c->builder()->CreateGEP(charType(), p, o);
#endif
    });
  }

  PolyTypePtr type(typedb&) const override {
    static MonoTypePtr tg0(TGen::make(0));
    static MonoTypePtr tg1(TGen::make(1));
    static MonoTypePtr tint(Prim::make("int"));
    static PolyTypePtr fty(new PolyType(2, qualtype(Func::make(tuplety(list(tg0, tint)), tg1))));
    return fty;
  }
};

class adjvtblptr : public op {
public:
  llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr&, const Exprs& es) override {
    llvm::Value* p = c->compile(es[0]);
    llvm::Value* o = c->compile(es[1]);

#if LLVM_VERSION_MAJOR >= 18
    // With opaque pointers, all pointer types are just 'ptr'
    llvm::Value* v2 = c->builder()->CreateLoad(ptrType(charType()), p);
    llvm::Value* v3 = c->builder()->CreateGEP(charType(), v2, o);
    llvm::Value* v4 = c->builder()->CreateLoad(charType(), v3);
    return withContext([&](auto&) {
      return c->builder()->CreateGEP(charType(), p, v4);
    });
#else
    llvm::Type* tppchar = llvm::PointerType::getUnqual(llvm::PointerType::getUnqual(
        withContext([](llvm::LLVMContext& ctx) { return llvm::Type::getInt8Ty(ctx); })));

    llvm::Value* v1 = c->builder()->CreateBitCast(p, tppchar, "c");
    llvm::Value* v2 = c->builder()->CreateLoad(
              v1->getType()->getPointerElementType(), v1
            );
    llvm::Value* v3 = c->builder()->CreateGEP(v2->getType()->getPointerElementType(),
            v2,
            o
          );
    llvm::Value* v4 = c->builder()->CreateLoad(
          v3->getType()->getPointerElementType(), v3
        );
    return withContext([&](auto&) {
      return c->builder()->CreateGEP(
        p->getType()->getPointerElementType(),
        p,
        v4
      );
    });
#endif
  }

  PolyTypePtr type(typedb&) const override {
    static MonoTypePtr tg0(TGen::make(0));
    static MonoTypePtr tg1(TGen::make(1));
    static MonoTypePtr tint(Prim::make("int"));
    static PolyTypePtr fty(new PolyType(2, qualtype(Func::make(tuplety(list(tg0, tint)), tg1))));
    return fty;
  }
};

// compile-time record deconstruction
class recHLabel : public op {
public:
  llvm::Value* apply(jitcc* c, const MonoTypes& tys, const MonoTypePtr&, const Exprs&) override {
    if (tys.size() != 1) {
      throw std::runtime_error("Internal error, recordHeadLabel applied incorrectly");
    }
    const Record* rty = is<Record>(tys[0]);
    if (rty == nullptr) {
      throw std::runtime_error("Internal error, recordHeadLabel applied to non-record type");
    }

    ExprPtr lbl(mkarray(rty->headMember().field, LexicalAnnotation::null()));
    lbl->type(qualtype(arrayty(prim<char>())));
    return c->compile(lbl);
  }

  PolyTypePtr type(typedb&) const override {
    static PolyTypePtr unsafeTy(new PolyType(1, qualtype(functy(list(tgen(0)), arrayty(prim<char>())))));
    return unsafeTy;
  }
};

class recHValue : public op {
public:
  llvm::Value* apply(jitcc* c, const MonoTypes& tys, const MonoTypePtr&, const Exprs& es) override {
    if (tys.size() != 1) {
      throw std::runtime_error("Internal error, recordHeadValue applied incorrectly");
    }
    auto* rty = is<Record>(tys[0]);
    if ((rty == nullptr) || rty->members().empty()) {
      throw std::runtime_error("Internal error, recordHeadValue applied to non-record type");
    }

    ExprPtr proj(new Proj(es[0], rty->headMember().field, es[0]->la()));
    proj->type(qualtype(rty->headMember().type));
    return c->compile(proj);
  }

  PolyTypePtr type(typedb&) const override {
    static PolyTypePtr unsafeTy(new PolyType(2, qualtype(functy(list(tgen(0)), tgen(1)))));
    return unsafeTy;
  }
};

class recTail : public op {
public:
  llvm::Value* apply(jitcc* c, const MonoTypes& tys, const MonoTypePtr&, const Exprs& es) override {
    if (tys.size() != 1) {
      throw std::runtime_error("Internal error, recordTail applied incorrectly");
    }
    auto* rty = is<Record>(tys[0]);
    if ((rty == nullptr) || rty->members().empty()) {
      throw std::runtime_error("Internal error, recordTail applied to non-record type");
    }

    MonoTypePtr rtty = rty->tailType();

    if (isUnit(rtty)) {
      // empty tail -- return unit
      ExprPtr p(new Unit(es[0]->la()));
      p->type(qualtype(prim<void>()));
      return c->compile(p);
    } else {
      return c->compile(es[0]);
    }
  }

  PolyTypePtr type(typedb&) const override {
    static PolyTypePtr unsafeTy(new PolyType(2, qualtype(functy(list(tgen(0)), tgen(1)))));
    return unsafeTy;
  }
};

class varHLabel : public op {
public:
  llvm::Value* apply(jitcc* c, const MonoTypes& tys, const MonoTypePtr&, const Exprs&) override {
    if (tys.size() != 1) {
      throw std::runtime_error("Internal error, varHLabel applied incorrectly");
    }
    const Variant* vty = is<Variant>(tys[0]);
    if (vty == nullptr) {
      throw std::runtime_error("Internal error, varHLabel applied to non-variant type");
    }

    std::string lbl = vty->headMember().selector;
    if (lbl.size() > 2 && lbl[0] == '.' && lbl[1] == 'f') {
      lbl = lbl.substr(2);
    }

    return c->compile(ExprPtr(mkarray(lbl, LexicalAnnotation::null())));
  }

  PolyTypePtr type(typedb&) const override {
    static PolyTypePtr unsafeTy(new PolyType(1, qualtype(functy(list(tgen(0)), arrayty(prim<char>())))));
    return unsafeTy;
  }
};

class varInjH : public op {
  llvm::Value* apply(jitcc* c, const MonoTypes& tys, const MonoTypePtr& rty, const Exprs& es) override {
    if (tys.size() != 1) {
      throw std::runtime_error("Internal error, varInjH applied incorrectly");
    }
    const Variant* vty = is<Variant>(rty);
    if (vty == nullptr) {
      throw std::runtime_error("Internal error, varInjH applied to non-variant type");
    }

    const Variant::Member& hm = vty->headMember();
    ExprPtr inje(new MkVariant(hm.selector, es[0], es[0]->la()));
    inje->type(qualtype(rty));
    return c->compile(inje);
  }

  PolyTypePtr type(typedb&) const override {
    static PolyTypePtr unsafeTy(new PolyType(2, qualtype(functy(list(tgen(0)), tgen(1)))));
    return unsafeTy;
  }
};

class varSplit : public op {
public:
  llvm::Value* callWith(jitcc* c, const ExprPtr& funcE, const MonoTypePtr& argTy, llvm::Value* argV) const {
    c->pushScope();
    try {
      std::string x = freshName();
      c->bindScope(x, argV);
      llvm::Value* r = c->compile(closcall(funcE, list(var(x, argTy, funcE->la())), funcE->la()));
      c->popScope();
      return r;
    } catch (...) {
      c->popScope();
      throw;
    }
  }

  // this is a good sign that we need a more systematic approach to function usage
  MonoTypePtr fnReturnType(const MonoTypePtr& fty) {
    if (const Func* f = is<Func>(fty)) {
      return f->result();
    } else if (const Exists* cf = is<Exists>(fty)) {
      if (const Record* ct = is<Record>(cf->absType())) {
        if (const Func* f = is<Func>(ct->member(".f0"))) {
          return f->result();
        } else {
          throw std::runtime_error("Not a closure: " + show(fty));
        }
      } else {
        throw std::runtime_error("Not a closure type: " + show(fty));
      }
    } else {
      throw std::runtime_error("Not a function type: " + show(fty));
    }
  }

  static llvm::Value* payloadValue(jitcc* c, const MonoTypePtr& mty, llvm::Value* pval) {
    return withContext([&](auto&) -> llvm::Value* {
      if (isUnit(mty)) {
        return cvalue(true);
      } else if (isLargeType(mty)) {
        return c->builder()->CreateBitCast(pval, toLLVM(mty, true));
      } else {
#if LLVM_VERSION_MAJOR >= 18
        return c->builder()->CreateLoad(toLLVM(mty, true), pval, false);
#elif LLVM_VERSION_MAJOR >= 16
        llvm::Value* tmp = c->builder()->CreateBitCast(pval, llvm::PointerType::getUnqual(toLLVM(mty, true)));
        return c->builder()->CreateLoad(tmp->getType()->getPointerElementType(), tmp, false);
#else
        return c->builder()->CreateLoad(c->builder()->CreateBitCast(pval, llvm::PointerType::getUnqual(toLLVM(mty, true))), false);
#endif
      }
    });
  }

  llvm::Value* apply(jitcc* c, const MonoTypes& tys, const MonoTypePtr&, const Exprs& es) override {
    // make sure we've got our types right
    MonoTypePtr vtyv   = tys[0];
    MonoTypePtr tfntyv = tys[2];

    auto* vty = is<Variant>(vtyv);
    if (vty == nullptr) {
      throw annotated_error(*es[0], "Internal error (received non-variant type in varSplit).");
    }

    // what variant member are we considering now as the head?
    const Variant::Member& vheadm = vty->headMember();

    // what is the final type we'll produce for this deconstruction?
    MonoTypePtr resultType = fnReturnType(tys[1]);

    // compile the variant, head-handler and tail-handler
    llvm::Value* var = c->compile(es[0]);

    return withContext([&](llvm::LLVMContext& ctx) -> llvm::Value* {
      // if the tail is 0, we can only possibly match the head
      if (isVoid(vty->tailType())) {
        // get an offset to the payload data
#if LLVM_VERSION_MAJOR >= 18
        llvm::Value* pval = c->builder()->CreateGEP(charType(), var, {cvalue(vty->payloadOffset())});
#else
        std::vector<llvm::Value*> idxs;
        idxs.push_back(cvalue(0));
        idxs.push_back(cvalue(vty->payloadOffset()));
#if LLVM_VERSION_MAJOR < 16
        llvm::Value* pval = c->builder()->CreateGEP(var, idxs);
#else
        llvm::Value* pval = c->builder()->CreateGEP(var->getType()->getPointerElementType(), var, idxs);
#endif
#endif
        // invoke the head case function with the payload value
        return callWith(c, es[1], vheadm.type, payloadValue(c, vheadm.type, pval));
      } else {
        // pull out the variant tag
#if LLVM_VERSION_MAJOR >= 18
        llvm::Value* tag  = c->builder()->CreateLoad(intType(), var, false);
#else
        llvm::Value* ptag = c->builder()->CreateBitCast(var, ptrType(intType()));
#if LLVM_VERSION_MAJOR < 16
        llvm::Value* tag  = c->builder()->CreateLoad(ptag, false);
#else
        llvm::Value* tag  = c->builder()->CreateLoad(ptag->getType()->getPointerElementType(), ptag, false);
#endif
#endif

        // compare the tag data to the head tag id
        llvm::Value* htagv  = cvalue(static_cast<int>(vheadm.id));
        llvm::Value* ishtag = c->builder()->CreateICmpEQ(tag, htagv);

        // get an offset to the payload data
#if LLVM_VERSION_MAJOR >= 18
        llvm::Value* pval = c->builder()->CreateGEP(charType(), var, {cvalue(vty->payloadOffset())});
#else
        std::vector<llvm::Value*> idxs;
        idxs.push_back(cvalue(0));
        idxs.push_back(cvalue(vty->payloadOffset()));
#if LLVM_VERSION_MAJOR < 16
        llvm::Value* pval = c->builder()->CreateGEP(var, idxs);
#else
        llvm::Value* pval = c->builder()->CreateGEP(var->getType()->getPointerElementType(), var, idxs);
#endif
#endif

        // either invoke the head case function, or the tail case function
        llvm::Function* thisFn = c->builder()->GetInsertBlock()->getParent();

        // for a condition, we need a 'then' branch, an 'else' branch, and a 'merge' block joining the two
        llvm::BasicBlock* thenBlock  = llvm::BasicBlock::Create(ctx, "then", thisFn);
        llvm::BasicBlock* elseBlock  = llvm::BasicBlock::Create(ctx, "else");
        llvm::BasicBlock* mergeBlock = llvm::BasicBlock::Create(ctx, "ifmerge");

        // compile 'then' branch flowing to 'merge' block
        c->builder()->CreateCondBr(ishtag, thenBlock, elseBlock);
        c->builder()->SetInsertPoint(thenBlock);

        llvm::Value* thenExp = callWith(c, es[1], vheadm.type, payloadValue(c, vheadm.type, pval));

        c->builder()->CreateBr(mergeBlock);
        thenBlock = c->builder()->GetInsertBlock(); // reset block pointer, in case compiling 'then' expression changed the active block

        // compile the 'else' branch
#if LLVM_VERSION_MAJOR < 16
        thisFn->getBasicBlockList().push_back(elseBlock);
#else
        thisFn->insert(thisFn->end(), elseBlock);
#endif
        c->builder()->SetInsertPoint(elseBlock);

        llvm::Value* elseExp = callWith(c, es[2], vty->tailType(), var);
        c->builder()->CreateBr(mergeBlock);
        elseBlock = c->builder()->GetInsertBlock(); // reset block pointer, in case compiling 'else' expression changed the active block

        // finally, merge blocks
#if LLVM_VERSION_MAJOR < 16
        thisFn->getBasicBlockList().push_back(mergeBlock);
#else
        thisFn->insert(thisFn->end(), mergeBlock);
#endif
        c->builder()->SetInsertPoint(mergeBlock);

        // and the final value is the phi merge of the two possible branches
        // (if it's a non-trivial type)
        if (isUnit(resultType)) {
          return cvalue(true);
        } else {
          llvm::PHINode* pn = c->builder()->CreatePHI(toLLVM(resultType, true), 2);
          pn->addIncoming(thenExp, thenBlock);
          pn->addIncoming(elseExp, elseBlock);

          return pn;
        }
      }
    });
  }

  PolyTypePtr type(typedb&) const override {
    static PolyTypePtr unsafeTy(new PolyType(4, qualtype(functy(list(tgen(0), closty(list(tgen(1)), tgen(3)), closty(list(tgen(2)), tgen(3))), tgen(3)))));
    return unsafeTy;
  }
};

// show a value of a type 'penum t v', the number 't' of a constructor in 'v'
//
// A type description can come with any number of constructors, so there is no code for each of them here: the numbers
// and the labels are two constant arrays, and penumLabel (funcdefs.C) looks for the number in the first.
class penumShow : public op {
public:
  llvm::Value *apply(jitcc *c, const MonoTypes &tys, const MonoTypePtr &,
                     const Exprs &es) override {
    const Variant *vty = isVariantPEnum(tys[0]);
    if (vty == nullptr) {
      throw annotated_error(*es[0], "Internal error, " + show(tys[0]) +
                                        " is not an application");
    }
    llvm::Value *id = c->compile(es[0]);
    if (!id->getType()->isIntegerTy()) {
      throw annotated_error(*es[0], "Cannot show " + show(tys[0]) +
                                        ", it is not a whole number");
    }
    const unsigned int bits = id->getType()->getIntegerBitWidth();

    const auto la = LexicalAnnotation::null();
    const auto text = [&](const std::string &s) { return ExprPtr(mkarray(s, la)); };

    Exprs numbers, labels;
    for (const auto &n : idsAsNumbers(vty->members(), bits)) {
      ExprPtr number(new Long(n.first, la));
      number->type(qualtype(primty("long")));
      numbers.push_back(number);
      labels.push_back(text("|" + n.second->selector + "|"));
    }
    if (numbers.empty()) {
      return c->compile(text("?"));
    }
    labels.push_back(text("?")); // (what penumLabel gives for any other number)

    const auto table = [&](const Exprs &xs, const MonoTypePtr &ty) {
      ExprPtr t(new MkArray(xs, la));
      t->type(qualtype(arrayty(ty)));
      return c->compile(t);
    };
    llvm::Value *numberTable = table(numbers, primty("long"));
    llvm::Value *labelTable = table(labels, arrayty(primty("char")));

    llvm::Function *f = c->lookupFunction(".penumLabel");
    if (f == nullptr) {
      throw std::runtime_error("Internal compiler error -- no penum label function defined.");
    }
    llvm::Value *other = bits > 64 ? c->compile(text("?")) : nullptr;

    return withContext([&](llvm::LLVMContext &) -> llvm::Value * {
      auto *b = c->builder();
      llvm::Value *n = b->CreateSExtOrTrunc(id, b->getInt64Ty());
      llvm::Value *r = fncall(b, f, f->getFunctionType(), list<llvm::Value *>(n, numberTable, labelTable));
      if (other != nullptr) {
        // (no constructor has a number that needs more than 64 bits)
        r = b->CreateSelect(b->CreateICmpEQ(b->CreateSExt(n, id->getType()), id), r, other);
      }
      return r;
    });
  }
  hobbes::PolyTypePtr type(typedb &) const override {
    static PolyTypePtr ty(new PolyType(
        1, qualtype(functy(list(tgen(0)), arrayty(prim<char>())))));
    return ty;
  }

private:
  using Numbers = std::map<int64_t, const Variant::Member *>;

  // the constructor that each number of this many bits stands for, by the number sign-extended to 64 bits (once
  // each: constructors may share an ID, and the first one with it gets it, as in a match)
  //
  // An ID has 32 bits. It stands for the number that it is, or for the negative number with the same bits.
  static Numbers idsAsNumbers(const Variant::Members &ms, unsigned int bits) {
    Numbers r;
    for (const auto &m : ms) {
      const llvm::APInt n(32, m.id);
      if (bits >= 32 || n.isIntN(bits)) {
        r.insert(std::make_pair(n.zextOrTrunc(bits).getSExtValue(), &m));
      }
    }
    if (bits > 1) {
      for (const auto &m : ms) {
        const llvm::APInt n(32, m.id);
        if (n.isNegative() && (bits >= 32 || n.isSignedIntN(bits))) {
          r.insert(std::make_pair(n.sextOrTrunc(bits).getSExtValue(), &m));
        }
      }
    }
    return r;
  }
};

/*
 * NOTE: stdstrsizeF and stdstrelemF assume a certain memory representation for std::string
 *       this makes them very efficient in e.g. large match expressions on std::string values
 *       however it also makes them very dangerous for cross platform / cross compiler use
 *       they have been disabled for this reason but some hobbes users may want to consider this option
class stdstrsizeF : public op {
  llvm::Value* apply(jitcc* c, const MonoTypes& tys, const MonoTypePtr& rty, const Exprs& es) {
    llvm::Value* str    = c->compile(es[0]);
    llvm::Value* mcast  = c->builder()->CreateBitCast(str, ptrType(ptrType(byteType())));
    llvm::Value* sdptr  = c->builder()->CreateLoad(mcast);
    llvm::Value* szptr  = c->builder()->CreateGEP(sdptr, cvalue(-24));
    llvm::Value* cszptr = c->builder()->CreateBitCast(szptr, ptrType(longType()));

    return c->builder()->CreateLoad(cszptr);
  }

  PolyTypePtr type(typedb& db) const {
    return polytype(qualtype(functy(list(lift<std::string*>::type(db)), lift<long>::type(db))));
  }
};

class stdstrelemF : public op {
  llvm::Value* apply(jitcc* c, const MonoTypes& tys, const MonoTypePtr& rty, const Exprs& es) {
    llvm::Value* str   = c->compile(es[0]);
    llvm::Value* mcast = c->builder()->CreateBitCast(str, ptrType(ptrType(byteType())));
    llvm::Value* sdptr = c->builder()->CreateLoad(mcast);
    llvm::Value* sptr  = c->builder()->CreateGEP(sdptr, c->compile(es[1]));
    llvm::Value* cptr  = c->builder()->CreateBitCast(sptr, ptrType(charType()));

    return c->builder()->CreateLoad(cptr);
  }

  PolyTypePtr type(typedb& db) const {
    return polytype(qualtype(functy(list(lift<std::string*>::type(db), lift<long>::type(db)), lift<char>::type(db))));
  }
};
*/
size_t stdstrsize(const std::string& x)           { return x.size(); }

// The index is compared with the string's length, as the index of an array
// is. This is a function that compiled code calls, not code compiled where
// the index is written, so the comparison is made whatever cc::checkArrayBounds
// says. (One unsigned comparison refuses a negative index too.)
char stdstrelem(const std::string& x, size_t i) {
  if (i >= x.size()) {
    throw std::runtime_error("Array index out of range: " + std::to_string(static_cast<long>(i)) + " in a string of length " + std::to_string(x.size()));
  }
  return x[i];
}

// a std::string_view, read the same way: its length is the one that the C++
// code that made the view gave it, and no program can change it
size_t strviewsize(const std::string_view& x) { return x.size(); }

char strviewelem(const std::string_view& x, size_t i) {
  if (i >= x.size()) {
    throw std::runtime_error("Array index out of range: " + std::to_string(static_cast<long>(i)) + " in a string view of length " + std::to_string(x.size()));
  }
  return x[i];
}

class packLongF : public op {
  llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr&, const Exprs& es) override {
    return withContext([&](auto&) {
      llvm::Value* c0 = c->builder()->CreateShl(c->builder()->CreateIntCast(c->compile(es[0]), longType(), false), 56);
      llvm::Value* c1 = c->builder()->CreateShl(c->builder()->CreateIntCast(c->compile(es[1]), longType(), false), 48);
      llvm::Value* c2 = c->builder()->CreateShl(c->builder()->CreateIntCast(c->compile(es[2]), longType(), false), 40);
      llvm::Value* c3 = c->builder()->CreateShl(c->builder()->CreateIntCast(c->compile(es[3]), longType(), false), 32);
      llvm::Value* c4 = c->builder()->CreateShl(c->builder()->CreateIntCast(c->compile(es[4]), longType(), false), 24);
      llvm::Value* c5 = c->builder()->CreateShl(c->builder()->CreateIntCast(c->compile(es[5]), longType(), false), 16);
      llvm::Value* c6 = c->builder()->CreateShl(c->builder()->CreateIntCast(c->compile(es[6]), longType(), false), 8);
      llvm::Value* c7 = c->builder()->CreateIntCast(c->compile(es[7]), longType(), false);

      return
        c->builder()->CreateOr(c0,c->builder()->CreateOr(c1,c->builder()->CreateOr(c2,c->builder()->CreateOr(c3,c->builder()->CreateOr(c4,c->builder()->CreateOr(c5,c->builder()->CreateOr(c6,c7)))))));
    });
  }

  PolyTypePtr type(typedb& db) const override {
    MonoTypePtr cty(Prim::make("char"));
    return polytype(0, qualtype(functy(list(cty, cty, cty, cty, cty, cty, cty, cty), lift<long>::type(db))));
  }
};

class packIntF : public op {
  llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr&, const Exprs& es) override {
    return withContext([&](auto&) {
      llvm::Value* c0 = c->builder()->CreateIntCast(c->compile(es[0]), intType(), false);
      llvm::Value* c1 = c->builder()->CreateIntCast(c->compile(es[1]), intType(), false);
      llvm::Value* c2 = c->builder()->CreateIntCast(c->compile(es[2]), intType(), false);
      llvm::Value* c3 = c->builder()->CreateIntCast(c->compile(es[3]), intType(), false);

      return
        c->builder()->CreateOr(
          c->builder()->CreateShl(c0, 24),
          c->builder()->CreateOr(
            c->builder()->CreateShl(c1, 16),
            c->builder()->CreateOr(
              c->builder()->CreateShl(c2, 8),
              c3
            )
          )
        );
    });
  }

  PolyTypePtr type(typedb& db) const override {
    MonoTypePtr cty(Prim::make("char"));
    return polytype(0, qualtype(functy(list(cty, cty, cty, cty), lift<int>::type(db))));
  }
};

class packShortF : public op {
  llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr&, const Exprs& es) override {
    return withContext([&](auto&) {
      llvm::Value* c0 = c->builder()->CreateIntCast(c->compile(es[0]), shortType(), false);
      llvm::Value* c1 = c->builder()->CreateIntCast(c->compile(es[1]), shortType(), false);

      return
        c->builder()->CreateOr(
          c->builder()->CreateShl(c0, 8),
          c1
        );
    });
  }

  PolyTypePtr type(typedb& db) const override {
    MonoTypePtr cty(Prim::make("char"));
    return polytype(0, qualtype(functy(list(cty, cty), lift<short>::type(db))));
  }
};

class cptrrefbyF : public op {
  llvm::Value* apply(jitcc* c, const MonoTypes&, const MonoTypePtr&, const Exprs& es) override {
    return withContext([&](auto&) {
#if LLVM_VERSION_MAJOR >= 18
      llvm::Value* tmp = offset(c->builder(), charType(), c->compile(es[0]), c->compile(es[1]));
      return c->builder()->CreateLoad(charType(), tmp, false);
#elif LLVM_VERSION_MAJOR >= 16
      llvm::Value* tmp = offset(c->builder(), c->compile(es[0]), c->compile(es[1]));
      return c->builder()->CreateLoad(tmp->getType()->getPointerElementType(), tmp, false);
#else
      return c->builder()->CreateLoad(
          offset(c->builder(), c->compile(es[0]), c->compile(es[1])), false);
#endif
    });
  }

  PolyTypePtr type(typedb& db) const override {
    return polytype(qualtype(functy(list(lift<char*>::type(db), lift<long>::type(db)), lift<char>::type(db))));
  }
};

void initDefOperators(cc* c) {
# define BINDF(n,v) c->bindLLFunc(n,v)
# define DEC(inst)  BINDF(#inst, new inst##_op())

  DEC(not); DEC(bnot);

  DEC(b2i); DEC(b2l); DEC(i2d); DEC(i2l); DEC(l2d); DEC(l2i16); DEC(l2f);
  DEC(s2i); DEC(i2f); DEC(f2d);
  
  DEC(tl2i); DEC(ti162l); DEC(ti2s); DEC(ti2b); DEC(tl2b);

  DEC(sneg); DEC(ineg); DEC(lneg); DEC(i16neg); DEC(fneg); DEC(dneg);

  DEC(ceq);   DEC(cneq);   DEC(clt);   DEC(clte);   DEC(cgt);   DEC(cgte);
  DEC(beq);   DEC(bneq);   DEC(blt);   DEC(blte);   DEC(bgt);   DEC(bgte);
  DEC(seq);   DEC(sneq);   DEC(slt);   DEC(slte);   DEC(sgt);   DEC(sgte);
  DEC(ieq);   DEC(ineq);   DEC(ilt);   DEC(ilte);   DEC(igt);   DEC(igte);
  DEC(leq);   DEC(lneq);   DEC(llt);   DEC(llte);   DEC(lgt);   DEC(lgte);
  DEC(i16eq); DEC(i16neq); DEC(i16lt); DEC(i16lte); DEC(i16gt); DEC(i16gte);
  DEC(feq);   DEC(fneq);   DEC(flt);   DEC(flte);   DEC(fgt);   DEC(fgte);
  DEC(deq);   DEC(dneq);   DEC(dlt);   DEC(dlte);   DEC(dgt);   DEC(dgte);

  DEC(bshl); DEC(blshr); DEC(bashr); DEC(band); DEC(bor); DEC(bxor);

  DEC(ishl); DEC(ilshr); DEC(iashr); DEC(iand); DEC(ior); DEC(ixor);
  DEC(lshl); DEC(llshr); DEC(lashr); DEC(land); DEC(lor); DEC(lxor);

  DEC(cadd);   DEC(csub);   DEC(cmul);   DEC(cdiv);   DEC(crem);
  DEC(badd);   DEC(bsub);   DEC(bmul);   DEC(bdiv);   DEC(brem);
  DEC(sadd);   DEC(ssub);   DEC(smul);   DEC(sdiv);   DEC(srem);
  DEC(iadd);   DEC(isub);   DEC(imul);   DEC(idiv);   DEC(irem);
  DEC(ladd);   DEC(lsub);   DEC(lmul);   DEC(ldiv);   DEC(lrem);
  DEC(i16add); DEC(i16sub); DEC(i16mul); DEC(i16div); DEC(i16rem);
  DEC(i16shl); DEC(i16lshr); DEC(i16ashr); DEC(i16and); DEC(i16or);DEC(i16xor);

  DEC(fadd);   DEC(fsub);   DEC(fmul);   DEC(fdiv);
  DEC(dadd);   DEC(dsub);   DEC(dmul);   DEC(ddiv);

  BINDF("if",         new ifexp());
  BINDF("id",         new idexp());
  BINDF(safeAssignMarker(), new idexp()); // what is assigned by an assignment written under Safe (see cexpr.C)
  BINDF(".cast",      new castexp());
  BINDF("unsafeCast", new castexp()); // perhaps qualify this so that 'memory-representation equivalence' can be decided safely at compile-time?

  // allocate space for some type
  BINDF("newPrim",  new newPrimfn(false));  // <-- don't 0-fill memory
  BINDF("newPrimZ", new newPrimfn(true));   // <-- _do_ 0-fill memory
  // newArray and newPrim hand back memory with nothing written to it, which is
  // memory a region has handed out before; newArrayZ and newPrimZ fill it with
  // zeros. The boot scripts use the first two only where everything in the
  // memory is written before any of it can be read.
  BINDF("newArray",  new newArrayfn(false));
  BINDF("newArrayZ", new newArrayfn(true));

  // polymorphic dynamic-size array functions
  BINDF("length",          new alenexp());
  BINDF("append",          new aconcatexp());
  BINDF("unsafeSetLength", new asetlen());

  // polymorphic static-size array functions
  BINDF("salength", new salenexp());
  BINDF("saelem",   new saelem());
  BINDF("saacopy",  new saacopy());

  // apply a C function generically
  BINDF("applyCFn", new applyCFn());

  // hidden runtime functions for C++ inheritance / pointer-adjustment
  BINDF(".adjustPtr",     new adjptr());
  BINDF(".adjustVtblPtr", new adjvtblptr());

  // hidden functions for generic record I/O
  BINDF(".recordHeadLabel", new recHLabel());
  BINDF(".recordHeadValue", new recHValue());
  BINDF(".recordTail",      new recTail());

  // hidden functions for generic variant I/O
  BINDF(".variantHeadLabel",  new varHLabel());
  BINDF(".variantSplit",      new varSplit());
  BINDF(".variantInjectHead", new varInjH());

  BINDF("penumShow",          new penumShow());

  // access std::string fields
  c->bind("stdstrsize", &stdstrsize);
  c->bind("stdstrelem", &stdstrelem);
  c->bind("strviewsize", &strviewsize);
  c->bind("strviewelem", &strviewelem);

  // pack primitive types (a bit of a hack to make pattern matching on strings faster)
  BINDF("packLong",  new packLongF());
  BINDF("packInt",   new packIntF());
  BINDF("packShort", new packShortF());

  // dereference through char pointers
  BINDF("cptrrefby", new cptrrefbyF());
}

}

