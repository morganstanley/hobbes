
#include "hobbes/reflect.H"
#include <hobbes/eval/jitcc.H>
#include <hobbes/eval/cexpr.H>
#include <hobbes/eval/ctype.H>
#include <hobbes/lang/expr.H>
#include <hobbes/lang/type.H>
#include <hobbes/util/llvm.H>
#include <hobbes/lang/preds/hasctor/variant.H>
#include <llvm/IR/Instruction.h>
#include <llvm/IR/LLVMContext.h>
#include <set>

#include <algorithm>

namespace hobbes {

Values removeUnit(const Values& vs, const MonoTypes& mts) {
  if (vs.size() != mts.size()) {
    throw std::runtime_error("Internal compiler error, misuse of 'removeUnit'.");
  } else {
    Values r;
    for (unsigned int i = 0; i < vs.size(); ++i) {
      if (!isUnit(mts[i])) {
        r.push_back(vs[i]);
      }
    }
    return r;
  }
}

MonoTypes removeUnit(const MonoTypes& mts) {
  MonoTypes r;
  for (const auto &mt : mts) {
    if (!isUnit(mt)) {
      r.push_back(mt);
    }
  }
  return r;
}

Record::Members removeUnit(const Record::Members& ms) {
  Record::Members r;
  for (const auto &m : ms) {
    if (!isUnit(m.type)) {
      r.push_back(m);
    }
  }
  return r;
}

// compile int constants for int switches
class compileIntConstF : public switchConst<llvm::ConstantInt*> {
public:
  llvm::ConstantInt* with(const Unit*   v) const override { return fail(*v); }
  llvm::ConstantInt* with(const Bool*   v) const override { return civalue(v->value()); }
  llvm::ConstantInt* with(const Char*   v) const override { return civalue(v->value()); }
  llvm::ConstantInt* with(const Byte*   v) const override { return civalue(v->value()); }
  llvm::ConstantInt* with(const Short*  v) const override { return civalue(v->value()); }
  llvm::ConstantInt* with(const Int*    v) const override { return civalue(v->value()); }
  llvm::ConstantInt* with(const Long*   v) const override { return civalue(v->value()); }
  llvm::ConstantInt* with(const Int128* v) const override { return civalue(v->value()); }
  llvm::ConstantInt* with(const Float*  v) const override { return fail(*v); }
  llvm::ConstantInt* with(const Double* v) const override { return fail(*v); }
private:
  [[noreturn]] llvm::ConstantInt* fail(const LexicallyAnnotated& la) const {
    throw annotated_error(la, "Internal error, can't switch on non-integral type");
  }
};

llvm::ConstantInt* toLLVMConstantInt(const PrimitivePtr& p) {
  return switchOf(p, compileIntConstF());
}

// Code that opens a package doesn't know the type that it hides. It sees a stand-in (see unpackedType)
// that takes up space, stored directly after the function, and always passes a pointer to it. What is
// packed has to be laid out and called that way, whatever is hidden, and a pack is the only place where
// both types are known. The next two functions make up the difference where there is one.

// A function has no parameter for a unit value, but one that is packed with unit (as a closure is, if it
// captures nothing that takes up space) is still passed the pointer. So it is compiled with a parameter
// for that, or it would take each argument for the one before it.
static ExprPtr withHiddenParameters(const Pack* v) {
  const MonoTypePtr vty = requireMonotype(v->type());
  const MonoTypePtr pty = repType(requireMonotype(v->expr()->type()));
  const auto*       ety = is<Exists>(vty);
  const auto*       rty = is<Record>(pty);
  if (ety == nullptr || rty == nullptr || rty->members().size() != 2 || !isUnit(rty->members()[1].type)) {
    return v->expr();
  }

  const MonoTypePtr uty  = unpackedType(ety);
  const auto*       urty = is<Record>(uty);
  const auto*       fty  = is<Func>(rty->members()[0].type);
  const auto*       ufty = urty != nullptr ? is<Func>(urty->members()[0].type) : nullptr;
  if (fty == nullptr || ufty == nullptr) {
    return v->expr();
  }

  MonoTypes       ps  = fty->parameters();
  const MonoTypes ups = ufty->parameters();
  bool            dropped = false; // is there a parameter that callers pass and the function doesn't have?
  bool            shifted = false; // and one that it does have after that?
  for (size_t i = 0; i < std::min(ps.size(), ups.size()); ++i) {
    if (!isUnit(ps[i])) {
      shifted = shifted || dropped;
    } else if (!isUnit(ups[i])) {
      ps[i]   = ups[i];
      dropped = true;
    }
  }
  if (!dropped) {
    return v->expr();
  }

  const auto* rec = is<MkRecord>(stripAssumpHead(v->expr()));
  if (const auto* f = rec != nullptr ? is<Fn>(stripAssumpHead(rec->fields()[0].second)) : nullptr) {
    ExprPtr nf = fn(f->varNames(), f->body(), f->la());
    nf->type(qualtype(functy(ps, fty->result())));

    MkRecord::FieldDefs fds = rec->fields();
    fds[0].second = nf;
    return mkrecord(fds, rec->la());
  } else if (shifted) {
    throw annotated_error(*v, "Can't pack a value of no size with a function that is defined elsewhere, and that takes other arguments after it (write the function out where it is packed)");
  } else {
    return v->expr();
  }
}

// A hidden value that is aligned more strictly than its stand-in (as anything with an int128 in it is) is
// not directly after the function: there is a hole between them. This is the size of that hole.
static int hiddenValueGap(const MonoTypePtr& packed, const MonoTypePtr& unpacked) {
  const auto* prty = is<Record>(packed);
  const auto* urty = is<Record>(unpacked);
  if (prty == nullptr || urty == nullptr || prty->members().size() != 2 || urty->members().size() != 2) {
    return 0;
  }
  return prty->members()[1].offset - urty->members()[1].offset;
}

// The record 'e' with that hole put ahead of the function, so that the two are together again
// (a record written at the pack, as every closure is, is just built that way. Any other can be in use
//  elsewhere, so a copy of it is packed)
static ExprPtr withLeadingPadding(const ExprPtr& e, const MonoTypePtr& ty, int len) {
  const auto*         made = is<MkRecord>(stripAssumpHead(e));
  const std::string   rn   = freshName();
  MkRecord::FieldDefs fds;
  Record::Members     ms;

  ms.push_back(Record::Member(".pad", arrayty(primty("char"), static_cast<size_t>(len))));
  for (const auto& m : is<Record>(ty)->members()) {
    ms.push_back(Record::Member(m.field, m.type));
    fds.push_back(MkRecord::FieldDef(m.field, proj(var(rn, ty, e->la()), m.field, e->la())));
  }

  ExprPtr r(new MkRecord(made != nullptr ? made->fields() : fds, e->la()));
  r->type(qualtype(Record::make(ms)));
  return made != nullptr ? r : let(rn, e, r, e->la());
}

// compilation is just a case analysis on expression constructors
class compileExpF : public switchExpr<llvm::Value*> {
public:
  compileExpF(const std::string& vname, jitcc* c) : c(c), vname(vname) {
  }

  llvm::Value* with(const Unit*    ) const override { return cvalue(true); } // should get optimized away -- unit should have no runtime representation
  llvm::Value* with(const Bool*   v) const override { return cvalue(v->value()); }
  llvm::Value* with(const Char*   v) const override { return cvalue(v->value()); }
  llvm::Value* with(const Byte*   v) const override { return cvalue(v->value()); }
  llvm::Value* with(const Short*  v) const override { return cvalue(v->value()); }
  llvm::Value* with(const Int*    v) const override { return cvalue(v->value()); }
  llvm::Value* with(const Long*   v) const override { return cvalue(v->value()); }
  llvm::Value* with(const Int128* v) const override { return cvalue(v->value()); }
  llvm::Value* with(const Float*  v) const override { return cvalue(v->value()); }
  llvm::Value* with(const Double* v) const override { return cvalue(v->value()); }

  llvm::Value* with(const Var* v) const override {
    return c->lookupVar(v->value(), requireMonotype(v->type()));
  }

  llvm::Value* with(const Let* v) const override {
    // compile the bound variable's value
    llvm::Value* var  = compile(v->varExpr());
    llvm::Value* body = nullptr;

    try {
      beginScope(v->var(), var);
      body = compile(v->bodyExpr());
      endScope();
    } catch (...) {
      endScope();
      throw;
    }

    return body;
  }

  llvm::Value* with(const LetRec* v) const override {
    try {
      this->c->pushScope();
      this->c->compileFunctions(v->bindings());
      llvm::Value* r = switchOf(v->bodyExpr(), *this);
      this->c->popScope();
      return r;
    } catch (...) {
      this->c->popScope();
      throw;
    }
  }

  llvm::Value* with(const Fn* v) const override {
    Func* fty = is<Func>(requireMonotype(v->type()));
    if (fty == nullptr) {
      throw annotated_error(*v, "Internal compiler error, not a function type: " + show(v->type()));
    }

    try {
      this->c->pushScope();
      llvm::Value* f = compileFunction(this->vname, v->varNames(), fty->parameters(), v->body());
      this->c->popScope();
      return f;
    } catch (...) {
      this->c->popScope();
      throw;
    }
  }

  llvm::Value* with(const App* v) const override {
    // for the special case of "operators", we should allow them to decide how to compile
    //   this allows us to use primitive instructions / control-flow
    if (Var* fv = is<Var>(stripAssumpHead(v->fn()))) {
      if (op* o = lookupOp(fv->value())) {
        return o->apply(this->c, requireMonotype(this->c->typeEnv(), v->args()), requireMonotype(v->type()), v->args());
      }
    }

    // it's a standard function call, invoke it in the standard way
    return withContext([this, v](auto&) {
      llvm::Value* r = fncall(builder(),
                              compile(v->fn()),
                              toLLVM(requireMonotype(this->c->typeEnv(), v->fn())),
                              compileArgs(this->c, v->args()));

      // the function called may be a C++ function, which may rely on its caller
      // to have widened the arguments that are narrower than a register
      extendCallArguments(r, requireMonotype(this->c->typeEnv(), v->args()));
      return r;
    });
  }

  llvm::Value* with(const Assign* v) const override {
    MonoTypePtr lty = requireMonotype(v->left()->type());
    MonoTypePtr rty = requireMonotype(v->right()->type());

    // A variant is stored in place, and 'match' binds what it holds by reference where that is a
    // record, a tuple or another variant. Assigned over with another constructor, the storage holds a
    // value of another type that the name the match bound still refers to as the first: a number
    // can be read as a pointer that way, from code with no type error in it. So under Safe, what is
    // assigned over can't have such a variant in it.
    // (Asked of both sides: they have one type, but where the target is a member of a function's
    //  argument, the type on the target's node can be a variable still, and says nothing.)
    if (assignedUnderSafe(v->right()) && (holdsVariantOfReferences(lty) || holdsVariantOfReferences(rty))) {
      throw annotated_error(*v,
        "A value of type " + show(holdsVariantOfReferences(lty) ? lty : rty) + " can't be assigned over under Safe: it has a variant in it, and a name that "
        "a match has bound to what the variant holds would refer to what is assigned in its place");
    }

    if (!isUnit(rty)) {
      // An assignment written under Safe compares each index on the way to
      // the place it assigns with its array's length, whatever
      // cc::checkArrayBounds says, as an index read under Safe is (elementM).
      llvm::Value* lhs = nullptr;
      {
        struct Checked {
          jitcc* c;
          bool   was;
          Checked(jitcc* c, bool always) : c(c), was(c->checkArrayBounds()) { if (always) { c->checkArrayBounds(true); } }
          ~Checked() { this->c->checkArrayBounds(this->was); }
          Checked(const Checked&) = delete;
          Checked& operator=(const Checked&) = delete;
        } checked(this->c, assignedUnderSafe(v->right()));
        lhs = compileRef(v->left());
      }
      llvm::Value* rhs = compile(v->right());

      withContext([&](auto&) {
        if (isLargeType(rty)) {
          memCopy(builder(), lhs, 8, rhs, 8, sizeOf(rty));
        } else {
          builder()->CreateStore(rhs, lhs);
        }
      });

      return with(rcast<const Unit*>(0));
    } else {
      return compile(v->right());
    }
  }

  llvm::Value* with(const MkArray* v) const override {
    MonoTypePtr ty  = requireMonotype(v->type());
    auto*      aty = is<Array>(ty);
    if (aty == nullptr) {
      throw annotated_error(*v, "Internal compiler error -- can't make array out of non-array type: " + show(ty));
    }

    // An array written out in full, of numbers, of records of them or of arrays of them, is made
    // here whole. (Compiled a member at a time, a record in it is a copy of a constant, made when
    // the code runs, and the array would be made again around the copies each time.)
    if (!v->values().empty() && writtenAsConstants(v)) {
      if (llvm::Constant* whole = toLLVMConstant(this->c, "", ExprPtr(const_cast<Expr*>(static_cast<const Expr*>(v)), [](Expr*) { }))) {
        return whole;
      }
    }

    Values vs = switchOf(v->values(), compileExpF("", this->c));

    bool constants = true;
    for (auto* ev : vs) {
      constants = constants && constantMember(ev, aty->type());
    }

    if (llvm::Value* cr = constants ? compileConstArray(aty->type(), vs) : nullptr) {
      // An array of constants is one array, made when the code is compiled, that every evaluation of
      // the literal gives: a string in a loop is not copied each time around. It is not a constant,
      // though. An array can be written to (where Safe is off), so it is in memory that can be, and
      // a write to it is there for whoever evaluates the literal next.
      return cr;
    } else {
      bool         isStoredPtr = (is<OpaquePtr>(aty->type()) != nullptr) || (is<Func>(aty->type()) != nullptr); // consistent with ctype.C, store opaque ptrs and functions in arrays as pointers
      llvm::Type*  elemTy      = toLLVM(aty->type(), isStoredPtr);
      llvm::Value* p           = compileAllocStmt(sizeof(long) + sizeOf(aty->type()) * vs.size(), std::max<size_t>(sizeof(long), alignment(aty->type())), ptrType(llvmVarArrType(elemTy)));

      withContext([&](auto&) {
        // store the array length
#if LLVM_VERSION_MAJOR >= 18
        llvm::Type* varrTy = varArrayType(elemTy);
        llvm::Value* alenp = structOffset(builder(), varrTy, p, 0);
#else
        llvm::Value* alenp = structOffset(builder(), p, 0);
#endif
        builder()->CreateStore(llvm::Constant::getIntegerValue(longType(), llvm::APInt(64, vs.size(), true)), alenp);

        // store the array contents
        if (!isUnit(aty->type())) {
#if LLVM_VERSION_MAJOR >= 18
          llvm::Value* adatap = structOffset(builder(), varrTy, p, 1);
#else
          llvm::Value* adatap = structOffset(builder(), p, 1);
#endif

          for (size_t i = 0; i < vs.size(); ++i) {
            llvm::Value* ev = vs[i];
#if LLVM_VERSION_MAJOR >= 18
            llvm::Value* ap = offset(builder(), elemTy, adatap, static_cast<int>(i));
#else
            llvm::Value* ap = offset(builder(), adatap, 0, i);
#endif

            // we only memcopy into an array if the data is large and isn't an opaque pointer (always write opaque pointers as pointers)
            if (!isStoredPtr && isLargeType(aty->type())) {
              memCopy(builder(), ap, 8, ev, 8, sizeOf(aty->type()));
            } else {
              builder()->CreateStore(ev, ap);
            }
          }
        }
      });

      return p;
    }
  }

  llvm::Value* with(const MkVariant* v) const override {
    MonoTypePtr mvty = requireMonotype(v->type());
    const Variant *vty = is<Variant>(mvty);
    if (vty == nullptr && show(v->value()) == "()") {
      vty = isVariantPEnum(mvty);
      if (vty != nullptr) {
        llvm::Type *uty = toLLVM(mvty);
        if (!uty->isIntegerTy()) {
          throw annotated_error(*v, "Cannot make a constructor of " + show(mvty) + ", it is not a whole number");
        }
        return withContext([&](auto &) {
          // (as wide as the type is in LLVM, which for a bool is not the byte that it is stored in)
          return llvm::Constant::getIntegerValue(
              uty, llvm::APInt(32, vty->id(v->label())).zextOrTrunc(uty->getIntegerBitWidth()));
        });
      }
    }
    if (vty == nullptr) { throw annotated_error(*v, "Internal compiler error, compiling variant without penum/variant type: " + show(v) + " :: " + show(v->type())); }

    llvm::Value* p  = compileAllocStmt(sizeOf(mvty), alignment(mvty), ptrType(byteType()));
    llvm::Value* tg = cvalue(vty->id(v->label()));
    llvm::Value* tv = compile(v->value());

    return withContext([&](auto&) {
      // store the variant tag
      builder()->CreateStore(tg, builder()->CreateBitCast(p, ptrType(intType())));

      // store the variant value
      MonoTypePtr  valty = requireMonotype(v->value()->type());
      auto byteOffset = [this](llvm::Value* base, unsigned int n) {
#if LLVM_VERSION_MAJOR >= 18
        return offset(builder(), charType(), base, n);
#else
        return offset(builder(), base, n);
#endif
      };
      llvm::Value* pp = byteOffset(p, vty->payloadOffset());

      // A variant is copied whole, as a value and into files, but has bytes that this constructor
      // doesn't use: any padding between the tag and the payload, and whatever a larger payload of
      // another constructor would take. The memory is recycled, so clear those bytes rather than have
      // what was there before go along with the copies.
      const unsigned int tagEnd     = sizeof(int);
      const unsigned int payloadEnd = vty->payloadOffset() + sizeOf(valty);
      if (vty->payloadOffset() > tagEnd) {
        memZero(builder(), byteOffset(p, tagEnd), 4, vty->payloadOffset() - tagEnd);
      }
      if (sizeOf(mvty) > payloadEnd) {
        memZero(builder(), byteOffset(p, payloadEnd), 1, sizeOf(mvty) - payloadEnd);
      }

      if (isUnit(valty)) {
        // don't store unit values
        // (asked first: a record of units or an array of no length is 'large' by its type,
        //  but it is a unit too, and there is no address to copy it from)
      } else if (isLargeType(valty)) {
        memCopy(builder(), pp, 8, tv, 8, sizeOf(valty));
      } else {
        // store data for this case inline in the variant
        // (functions should be stored as pointers)
        builder()->CreateStore(tv, builder()->CreateBitCast(pp, ptrType(toLLVM(valty, is<Func>(valty)))));
      }

      return builder()->CreateBitCast(p, toLLVM(mvty, true));
    });
  }

  llvm::Value* with(const MkRecord* v) const override {
    MonoTypePtr mrty = requireMonotype(v->type());
    auto*     rty  = is<Record>(mrty);
    if (rty == nullptr) { throw annotated_error(*v, "Internal compiler error, compiling record without record type: " + show(v) + " :: " + show(v->type())); }

    RecordValue vs = compileRecordFields(v->fields());

    // for the odd case where all fields are unit
    if (vs.empty()) {
      return cvalue(true);
    }

    bool constants = true;
    for (const auto& fv : vs) {
      constants = constants && constantMember(fv.second, rty->member(fv.first));
    }

    if (llvm::Value* cr = constants ? compileConstRecord(vs, rty) : nullptr) {
      // A record of constants is copied from one: the record can be written to, and each evaluation
      // of the literal makes a record of its own (as it does when a member is not a constant).
      llvm::Value* p = compileAllocStmt(sizeOf(mrty), alignment(mrty), toLLVM(mrty, true));
      withContext([&](auto&) { memCopy(builder(), p, 8, cr, 1, sizeOf(mrty)); });
      return p;
    } else {
      llvm::Value* p = compileAllocStmt(sizeOf(mrty), alignment(mrty), toLLVM(mrty, true));

      for (const auto &v : vs) {
        llvm::Value* fv  = v.second;
#if LLVM_VERSION_MAJOR >= 18
        llvm::Value* fp  = structFieldPtr(p, rty->alignedIndex(v.first), toLLVM(mrty));
#else
        llvm::Value* fp  = structFieldPtr(p, rty->alignedIndex(v.first));
#endif
        MonoTypePtr  fty = rty->member(v.first);

        withContext([&](auto&) {
          if (isLargeType(fty)) {
            memCopy(builder(), fp, 8, fv, 8, sizeOf(fty));
          } else {
            builder()->CreateStore(fv, fp);
          }
        });
      }

      return p;
    }
  }

  llvm::Value* with(const AIndex* v) const override {
    MonoTypePtr  aity = requireMonotype(v->type());
    llvm::Value* ar   = compile(v->array());
    llvm::Value* ir   = compile(v->index());
    checkArrayIndex(v->la(), ar, ir);
    if (isUnit(aity)) {
      return with(rcast<const Unit*>(0));
    }

    return withContext([&](auto&) -> llvm::Value* {
#if LLVM_VERSION_MAJOR >= 18
      bool isElemPtr = (is<OpaquePtr>(aity) != nullptr) || (is<Func>(aity) != nullptr);
      llvm::Type* elemLLTy = toLLVM(aity, isElemPtr);
      llvm::Value* ard = structOffset(builder(), varArrayType(elemLLTy), ar, 1);
      llvm::Value* p   = offset(builder(), elemLLTy, ard, ir);
      if (isLargeType(aity)) {
        return p;
      } else {
        return loadValue(builder(), elemLLTy, p);
      }
#else
      llvm::Value* ard = structOffset(builder(), ar, 1); // get the array's data pointer
      llvm::Value* p   = offset(builder(), ard, 0, ir);  // and index into it

      if (isLargeType(aity)) {
        return p;
      } else {
        return loadValue(builder(), p->getType()->getPointerElementType(), p);
      }
#endif
    });
  }

  // an index is compared with the length the array carries before it is used
  // to read or write an element, unless the compiler has been told not to
  // (cc::checkArrayBounds, and jitcc::checkIndex for the comparison)
  void checkArrayIndex(const LexicalAnnotation& la, llvm::Value* ar, llvm::Value* ir) const {
    if (!this->c->checkArrayBounds()) {
      return;
    }

    llvm::Value* len = withContext([&](llvm::LLVMContext&) {
#if LLVM_VERSION_MAJOR >= 18
      return builder()->CreateLoad(longType(), structOffset(builder(), varArrayType(boolType()), ar, 0), false, "alen");
#elif LLVM_VERSION_MAJOR >= 16
      return builder()->CreateLoad(longType(), structOffset(builder(), ar, 0), false, "alen");
#else
      return builder()->CreateLoad(structOffset(builder(), ar, 0), false, "alen");
#endif
    });
    this->c->checkIndex(la, ir, len);
  }

  // apply a case expression's default expression across every constructor not accounted for
  void resolveCaseDefault(const Variant* vty, Case* v) const {
    if (v->defaultExpr().get() != nullptr) {
      std::string pn = freshName();

      for (const auto &vm : vty->members()) {
        if (!v->hasBinding(vm.selector)) {
          v->addBinding(vm.selector, pn, v->defaultExpr());
        }
      }
    }
  }

  llvm::Value* with(const Case* v) const override {
    MonoTypePtr casety = requireMonotype(v->type());
    MonoTypePtr varty  = requireMonotype(v->variant()->type());
    auto*    vty    = is<Variant>(varty);
    if (vty == nullptr) {
      throw annotated_error(*v, "Internal compiler error (received non-variant type in case).");
    }
    resolveCaseDefault(vty, const_cast<Case*>(v));

    // compile the variant and pull out the tag and value
    llvm::Value* var  = compile(v->variant());
#if LLVM_VERSION_MAJOR >= 18
    llvm::Value* tag  = withContext([this, var](auto&) { return builder()->CreateLoad(intType(), var, false); });
    llvm::Value* pval = withContext([&, this](auto&) { return builder()->CreateGEP(charType(), var, {cvalue(vty->payloadOffset())}); });
#else
    llvm::Value* ptag = withContext([this, var](auto&) { return builder()->CreateBitCast(var, ptrType(intType())); });
#if LLVM_VERSION_MAJOR < 16
    llvm::Value* tag  = withContext([this, ptag](auto&) { return builder()->CreateLoad(ptag, false); });
#else
    llvm::Value* tag  = withContext([this, ptag](auto&) { return builder()->CreateLoad(ptag->getType()->getPointerElementType(), ptag, false); });
#endif

    std::vector<llvm::Value*> idxs;
    idxs.push_back(cvalue(0));
    idxs.push_back(cvalue(vty->payloadOffset()));
#if LLVM_VERSION_MAJOR < 16
    llvm::Value* pval = withContext([&, this](auto&) { return builder()->CreateGEP(var, idxs); });
#else
    llvm::Value* pval = withContext([&, this](auto&) { return builder()->CreateGEP(var->getType()->getPointerElementType(), var, idxs); });
#endif
#endif

    llvm::Function*   thisFn     = withContext([this](auto&) { return builder()->GetInsertBlock()->getParent(); });
    llvm::BasicBlock* failBlock  = withContext([thisFn](llvm::LLVMContext& c) {
      return llvm::BasicBlock::Create(c, "casefail", thisFn);
    });
    llvm::BasicBlock* mergeBlock = withContext([thisFn](llvm::LLVMContext& c) {
      return llvm::BasicBlock::Create(c, "casemerge", thisFn);
    });
    llvm::SwitchInst* s          = withContext([&](auto&) {
      return builder()->CreateSwitch(tag, failBlock, v->bindings().size());
    });

    using MergeLink = std::pair<llvm::Value *, llvm::BasicBlock *>;
    using MergeLinks = std::vector<MergeLink>;
    MergeLinks mergeLinks;

    // Constructors with the same payload type may share an ID, and one can be named twice where there is a
    // default. A switch can't have a case twice (LLVM would allocate without end for the jump table), so the
    // first binding for an ID gets it, as the first constructor does in variantSplit.
    std::set<unsigned int> caseIDs;

    for (const auto &b : v->bindings()) {
      unsigned int      caseID    = vty->id(b.selector);
      if (!caseIDs.insert(caseID).second) {
        continue;
      }
      withContext([&](llvm::LLVMContext& c) {
        llvm::BasicBlock* caseBlock = llvm::BasicBlock::Create(c, "case_" + str::from(caseID), thisFn);

        builder()->SetInsertPoint(caseBlock);
        bool scoped = false; // the payload's type can fail to lower before its scope opens
        try {
          MonoTypePtr valty = vty->payload(b.selector);

          if (isUnit(valty)) {
            beginScope(b.vname, cvalue(true)); // this is unit, so should never be looked at
            scoped = true;
          } else {
            // otherwise the data here is available inline
            // (and functions are stored as pointers)
            llvm::Type*  lty      = toLLVM(valty, is<Func>(valty) != nullptr);
#if LLVM_VERSION_MAJOR >= 18
            llvm::Value* pointval = pval;
#else
            llvm::Value* pointval = builder()->CreateBitCast(pval, ptrType(lty));
#endif
            llvm::Value* val      = isLargeType(valty) ? pointval : loadValue(builder(), lty, pointval);

            beginScope(b.vname, val);
            scoped = true;
          }

          llvm::Value* caseValue = switchOf(b.exp, compileExpF("", this->c));
          mergeLinks.push_back(MergeLink(caseValue, builder()->GetInsertBlock()));
          builder()->CreateBr(mergeBlock);
          endScope();
        } catch (...) {
          if (scoped) endScope();
          throw;
        }

        s->addCase(llvm::ConstantInt::get(llvm::IntegerType::get(c, 32),
                                          scast<uint64_t>(caseID)), caseBlock);
      });
    }

    // fill in the default (failure) target for variant matching
    llvm::Function* f = this->c->lookupFunction(".failvarmatch");
    if (f == nullptr) { throw std::runtime_error("Internal compiler error -- no default variant match failure handler defined."); }

    const size_t firstLine = v->la().p0.first == 0 ? 0 : v->la().p0.first - 1;
    auto ltxts = v->la().lines(firstLine, v->la().p1.first);
    auto ltxt  = !ltxts.empty() ? ltxts[0] : "???";

    return withContext([&](auto&) -> llvm::Value* {
      builder()->SetInsertPoint(failBlock);
      fncall(builder(), f, f->getFunctionType(), list(
        this->c->internConstString(v->la().filename()),
        cvalue(scast<long>(v->la().p0.first)),
        this->c->internConstString(ltxt),
        builder()->CreateBitCast(var, ptrType(charType()))
      ));
      builder()->CreateUnreachable();

      // now if the result type is unit, it can be trivially constructed, else merge potential branch results
      builder()->SetInsertPoint(mergeBlock);
      if (isUnit(casety)) {
        return cvalue(true);
      } else {
        llvm::PHINode* pn = builder()->CreatePHI(toLLVM(casety, true), mergeLinks.size());
        for (const auto &mergeLink : mergeLinks) {
          pn->addIncoming(mergeLink.first, mergeLink.second);
        }
        return pn;
      }
    });
  }

  llvm::Value* with(const Switch* v) const override {
    MonoTypePtr casety = requireMonotype(v->type());

    // prepare to switch on the discriminant
    llvm::Value* e = compile(v->expr());

    llvm::Function*   thisFn     = withContext([this](auto&) {
      return builder()->GetInsertBlock()->getParent();
    });
    llvm::BasicBlock* failBlock  = withContext([thisFn](llvm::LLVMContext& c) {
      return llvm::BasicBlock::Create(c, "casefail", thisFn);
    });
    llvm::BasicBlock* mergeBlock = withContext([thisFn](llvm::LLVMContext& c) {
      return llvm::BasicBlock::Create(c, "casemerge", thisFn);
    });
    llvm::SwitchInst* s          = withContext([&](auto&) {
      return builder()->CreateSwitch(e, failBlock, v->bindings().size());
    });

    using MergeLink = std::pair<llvm::Value *, llvm::BasicBlock *>;
    using MergeLinks = std::vector<MergeLink>;
    MergeLinks mergeLinks;

    return withContext([&](auto& c) -> llvm::Value* {
      size_t i = 0;
      for (const auto& b : v->bindings()) {
        size_t caseID = i++;
        llvm::BasicBlock* caseBlock = llvm::BasicBlock::Create(c, "case_" + str::from(caseID), thisFn);

        builder()->SetInsertPoint(caseBlock);
        llvm::Value* caseValue = compile(b.exp);
        mergeLinks.push_back(MergeLink(caseValue, builder()->GetInsertBlock()));
        builder()->CreateBr(mergeBlock);

        s->addCase(toLLVMConstantInt(b.value), caseBlock);
      }

      // fill in the default (failure) target
      if (v->defaultExpr()) {
        builder()->SetInsertPoint(failBlock);
        llvm::Value* defValue = compile(v->defaultExpr());
        mergeLinks.push_back(MergeLink(defValue, builder()->GetInsertBlock()));
        builder()->CreateBr(mergeBlock);
      } else {
        builder()->CreateUnreachable();
      }

      // now just merge each of the case blocks to a final value
      builder()->SetInsertPoint(mergeBlock);
      if (isUnit(casety)) {
        return cvalue(true);
      } else {
        llvm::PHINode* pn = builder()->CreatePHI(toLLVM(casety, true), mergeLinks.size());
        for (const auto &mergeLink : mergeLinks) {
          pn->addIncoming(mergeLink.first, mergeLink.second);
        }
        return pn;
      }
    });
  }

  llvm::Value* with(const Proj* v) const override {
    auto* rty = is<Record>(requireMonotype(v->record()->type()));
    if (rty == nullptr) {
      throw annotated_error(*v, "Internal compiler error (received non-record type in projection).");
    }

    llvm::Value* rec  = compile(v->record());
    MonoTypePtr  fty  = rty->member(v->field());

    if (isUnit(fty)) {
      // we don't need to look up unit
      return cvalue(true);
    }

    // switched to using packed records and manually-determined padding
#if LLVM_VERSION_MAJOR >= 18
    llvm::Value* rp = structFieldPtr(rec, rty->alignedIndex(v->field()), toLLVM(requireMonotype(v->record()->type())));
#else
    llvm::Value* rp = structFieldPtr(rec, rty->alignedIndex(v->field()));
#endif

    return withContext([&](auto&) -> llvm::Value* {
      if (auto* op = is<OpaquePtr>(fty)) {
        if (op->storedContiguously()) {
          return builder()->CreateBitCast(rp, ptrType(byteType()));
        } else {
#if LLVM_VERSION_MAJOR >= 18
          return builder()->CreateLoad(toLLVM(fty), rp, false);
#elif LLVM_VERSION_MAJOR >= 16
          return builder()->CreateLoad(rp->getType()->getPointerElementType(), rp, false);
#else
          return builder()->CreateLoad(rp, false);
#endif
        }
      } else if (isLargeType(fty)) {
        return rp;
      } else {
#if LLVM_VERSION_MAJOR >= 18
        return loadValue(builder(), toLLVM(fty, true), rp);
#else
        return loadValue(builder(), rp->getType()->getPointerElementType(), rp);
#endif
      }
    });
  }

  llvm::Value* with(const Assump* v) const override {
    // because we explicitly discard these type assumptions before compilation, this case should never happen
    return switchOf(v->expr(), *this);
  }

  llvm::Value* with(const Pack* v) const override {
    const ExprPtr     e   = withHiddenParameters(v);
    const MonoTypePtr pty = repType(requireMonotype(e->type()));
    const int         gap = hiddenValueGap(pty, unpackedType(requireMonotype(v->type())));

    llvm::Value* ev = compile(gap > 0 ? withLeadingPadding(e, pty, gap) : e);
    llvm::Type*  et = toLLVM(requireMonotype(v->type()), true);

    return withContext([&](auto&) {
      if (gap > 0) {
        // (the package starts at its function)
        ev = offset(builder(), byteType(), builder()->CreateBitCast(ev, ptrType(byteType())), gap);
      }
      return builder()->CreateBitCast(ev, et);
    });
  }

  llvm::Value* with(const Unpack* v) const override {
    llvm::Value* var  = compile(v->package());
    llvm::Value* body = nullptr;

    try {
      beginScope(v->varName(), var);
      body = compile(v->expr());
      endScope();
    } catch (...) {
      endScope();
      throw;
    }

    return body;
  }
private:
  jitcc*      c;
  std::string vname;

  // whether an expression is only numbers and such, and records and arrays of them
  static bool writtenAsConstants(const Expr* e) {
    if (const auto* a = dynamic_cast<const Assump*>(e)) {
      return writtenAsConstants(a->expr().get());
    } else if (const auto* r = dynamic_cast<const MkRecord*>(e)) {
      if (r->fields().empty()) { return false; }
      for (const auto& f : r->fields()) {
        if (!writtenAsConstants(f.second.get())) { return false; }
      }
      return true;
    } else if (const auto* xs = dynamic_cast<const MkArray*>(e)) {
      if (xs->values().empty()) { return false; }
      for (const auto& x : xs->values()) {
        if (!writtenAsConstants(x.get())) { return false; }
      }
      return true;
    }
    return dynamic_cast<const Primitive*>(e) != nullptr && dynamic_cast<const Unit*>(e) == nullptr;
  }

  // whether this is what an assignment written under Safe assigns (see func.H)
  static bool assignedUnderSafe(const ExprPtr& rhs) {
    if (const App* ap = is<App>(stripAssumpHead(rhs))) {
      if (const Var* f = is<Var>(stripAssumpHead(ap->fn()))) {
        return f->value() == safeAssignMarker();
      }
    }
    return false;
  }

  // Whether a value of this type has in it, in place, a variant that a match would bind a reference
  // into: one with a constructor for a record, a tuple, a fixed-length array or another variant.
  // (What a variant holds that is a number or a pointer is bound by value. An array, and a value of
  // a recursive type, is a pointer to storage of its own, which assigning over the pointer leaves.)
  static bool holdsVariantOfReferences(const MonoTypePtr& t) {
    MonoTypePtr rt = repType(t);
    if (const Variant* vt = is<Variant>(rt)) {
      for (const auto& m : vt->members()) {
        if (!isUnit(m.type) && isLargeType(m.type)) {
          return true;
        }
      }
      return false;
    } else if (const Record* r = is<Record>(rt)) {
      for (const auto& m : r->members()) {
        if (holdsVariantOfReferences(m.type)) {
          return true;
        }
      }
      return false;
    } else if (const FixedArray* fa = is<FixedArray>(rt)) {
      return holdsVariantOfReferences(fa->type());
    }
    return false;
  }

  // Whether a compiled member of type 'ty' may go into a constant record or array.
  //
  // What makes those constants takes a member that is held by reference (a record, say) from the
  // initializer of the constant global it points to. That is the member only if the pointer is to a
  // global of its own. A member of a constant record, or an element of a constant array, is a pointer
  // into that constant, and as its first member is the constant itself: taken that way, the whole outer
  // record would be copied in the member's place, or the pointer stored there. Such a member has to be
  // copied from where it points when the code runs.
  bool constantMember(llvm::Value* v, const MonoTypePtr& ty) const {
    if (!isLargeType(ty) || llvm::dyn_cast<llvm::Constant>(v) == nullptr) {
      return true;
    }
    auto* gv = llvm::dyn_cast<llvm::GlobalVariable>(v);
    return gv != nullptr && gv->isConstant() && gv->hasInitializer() &&
           this->c->module()->getDataLayout().getTypeAllocSize(gv->getInitializer()->getType()) == sizeOf(ty);
  }

  llvm::Value* compileConstArray(const MonoTypePtr& ty, const Values& vs) const {
    auto *elemTy = is<Func>(ty) != nullptr ? ptrType(toLLVM(ty)) : toLLVM(ty);
    return withContext([&](auto&) {
       // take care to refer to global array constants by reference (a bit awkward!)
       // Use elemTy->isPointerTy() rather than is<Array>(ty) to correctly handle
       // type aliases (e.g. darray) that resolve to Array through TAbs substitution
       return tryMkConstVarArray(builder(), this->c->module(), elemTy, vs, elemTy->isPointerTy());
    });
  }

  llvm::Value* compileConstRecord(const RecordValue& vs, const Record* rty) const {
    return withContext([&](auto&) {
      return tryMkConstRecord(builder(), this->c->module(), vs, rty);
    });
  }

  llvm::Value* compile(const ExprPtr& e) const {
    return switchOf(e, compileExpF("",this->c));
  }

  llvm::IRBuilder<>* builder() const {
    return this->c->builder();
  }

  op* lookupOp(const std::string& fname) const {
    return this->c->lookupOp(fname);
  }

  llvm::Function* compileFunction(const std::string& name, const str::seq& argns, const MonoTypes& argtys, const ExprPtr& exp) const {
    return this->c->compileFunction(name, argns, argtys, exp);
  }

  llvm::Value* compileAllocStmt(size_t sz, size_t asz, llvm::Type* mty) const {
    return this->c->compileAllocStmt(sz, asz, mty);
  }

  void beginScope(const std::string& vname, llvm::Value* v) const {
    this->c->pushScope();
    this->c->bindScope(vname, v);
  }

  void endScope() const {
    this->c->popScope();
  }

#if LLVM_VERSION_MAJOR >= 18
  llvm::Value* structFieldPtr(llvm::Value* r, unsigned int i, llvm::Type* structTy) const {
    return withContext([=](auto&) { return structOffset(builder(), structTy, r, i); });
  }
#else
  llvm::Value* structFieldPtr(llvm::Value* r, unsigned int i) const {
    return withContext([=](auto&) { return structOffset(builder(), r, i); });
  }
#endif

  RecordValue compileRecordFields(const MkRecord::FieldDefs& fs) const {
    RecordValue r;
    for (const auto &f : fs) {
      if (!isUnit(requireMonotype(f.second->type()))) {
        llvm::Value* v = compile(f.second);
        r.push_back(FieldValue(f.first, v));
      }
    }
    return r;
  }

  // we can only meaningfully compile three kinds of terms to references right now
  //   * global variables
  //   * array indexes
  //   * record fields
  llvm::Value* compileRef(const ExprPtr& ae) const {
    const ExprPtr& e = stripAssumpHead(ae);

    if (const Var* gv = is<Var>(e)) {
      MonoTypePtr  vty = requireMonotype(gv->type());
      llvm::Value* vl  = this->c->lookupVarRef(gv->value());

      if (vl == nullptr) {
        throw annotated_error(*e, "Failed to get reference to global variable: " + writtenVarName(gv->value()));
      }

#if LLVM_VERSION_MAJOR >= 18
      return withContext([&](auto&) { return isLargeType(vty) ? builder()->CreateLoad(toLLVM(vty, true), vl) : vl; });
#elif LLVM_VERSION_MAJOR >= 16
      return withContext([&](auto&) { return isLargeType(vty) ? builder()->CreateLoad(vl->getType()->getPointerElementType(), vl) : vl; });
#else
      return withContext([&](auto&) { return isLargeType(vty) ? builder()->CreateLoad(vl) : vl; });
#endif
    } else if (const AIndex* ai = is<AIndex>(e)) {
      MonoTypePtr  aity = requireMonotype(ai->type());
      llvm::Value* ar   = compile(ai->array());
      llvm::Value* ir   = compile(ai->index());
      checkArrayIndex(ai->la(), ar, ir);

#if LLVM_VERSION_MAJOR >= 18
      bool isElemPtr = (is<OpaquePtr>(aity) != nullptr) || (is<Func>(aity) != nullptr);
      llvm::Type* elemLLTy = toLLVM(aity, isElemPtr);
      llvm::Value* ard = withContext([&](auto&) {
        return structOffset(builder(), varArrayType(elemLLTy), ar, 1);
      });
      llvm::Value* p   = withContext([&](auto&) {
        return offset(builder(), elemLLTy, ard, ir);
      });
#else
      llvm::Value* ard = withContext([this, ar](auto&) {
        return structOffset(builder(), ar, 1); // get the array's 'data' pointer
      });
      llvm::Value* p   = withContext([&](auto&) {
        return offset(builder(), ard, 0, ir);  // and index into it
      });
#endif

      return p;
    } else if (const Proj* rp = is<Proj>(e)) {
      auto* rty = is<Record>(requireMonotype(rp->record()->type()));
      if (rty == nullptr) {
        throw annotated_error(*e, "Internal compiler error (received non-record type in projection).");
      }

      llvm::Value* rec  = compile(rp->record());
      MonoTypePtr  fty  = requireMonotype(rp->type());

      // switched to using packed records and manually-determined padding
#if LLVM_VERSION_MAJOR >= 18
      llvm::Value* p = structFieldPtr(rec, rty->alignedIndex(rp->field()), toLLVM(requireMonotype(rp->record()->type())));
#else
      llvm::Value* p = structFieldPtr(rec, rty->alignedIndex(rp->field()));
#endif

      if (auto* op = is<OpaquePtr>(fty)) {
        if (op->storedContiguously()) {
          return withContext([&](auto&) {
            return builder()->CreateBitCast(p, ptrType(byteType()));
          });
        }
      }

      return p;
    } else if (const App* ap = is<App>(e)) {
      if (const Var* f = is<Var>(ap->fn())) {
        if (f->value() == "saelem" && ap->args().size() == 2) {
          llvm::Value* ar = compile(ap->args()[0]);
          llvm::Value* i  = compile(ap->args()[1]);

          // the element that is assigned to is one the array has, as it is for xs[i] <- v
          if (const FixedArray* aty = is<FixedArray>(requireMonotype(ap->args()[0]->type()))) {
            this->c->checkIndex(ap->args()[1]->la(), i, cvalue(aty->requireLength()));
          }

          // an array of no size is a unit: there is no address to index from (nor a valid index),
          // but code that is written for arrays of any length still has to compile
          if (isUnit(requireMonotype(ap->args()[0]->type()))) {
            return withContext([&](auto&) -> llvm::Value* {
              return llvm::Constant::getNullValue(ptrType(toLLVM(requireMonotype(ap->type()), true)));
            });
          }

#if LLVM_VERSION_MAJOR >= 18
          {
            MonoTypePtr elemTy = requireMonotype(ap->type());
            bool isElemPtr = (is<OpaquePtr>(elemTy) != nullptr) || (is<Func>(elemTy) != nullptr);
            return withContext([&](auto&) { return offset(builder(), toLLVM(elemTy, isElemPtr), ar, i); });
          }
#else
          return withContext([&](auto&) { return offset(builder(), ar, 0, i); });
#endif
        }
      }
    }

    throw annotated_error(*e, "Cannot assign to non l-value: " + show(e));
  }
};

llvm::Value* toLLVM(jitcc* c, const ExprPtr& exp) {
  return switchOf(exp, compileExpF("", c));
}

// used for compiling recursive functions
llvm::Value* toLLVM(jitcc* c, const std::string& vname, const ExprPtr& exp) {
  return switchOf(exp, compileExpF(vname, c));
}

// try to compile an expression to a constant value (or a null pointer if it can't be done)
class compileConstExpF : public switchExpr<llvm::Constant*> {
public:
  std::string vname;
  compileConstExpF(jitcc* c, const std::string& vname) : vname(vname), c(c) { }

  llvm::Constant* with(const Unit*    ) const override { return cvalue(true); } // should get optimized away -- unit should have no runtime representation
  llvm::Constant* with(const Bool*   v) const override { return cvalue(v->value()); }
  llvm::Constant* with(const Char*   v) const override { return cvalue(v->value()); }
  llvm::Constant* with(const Byte*   v) const override { return cvalue(v->value()); }
  llvm::Constant* with(const Short*  v) const override { return cvalue(v->value()); }
  llvm::Constant* with(const Int*    v) const override { return cvalue(v->value()); }
  llvm::Constant* with(const Long*   v) const override { return cvalue(v->value()); }
  llvm::Constant* with(const Int128* v) const override { return cvalue(v->value()); }
  llvm::Constant* with(const Float*  v) const override { return cvalue(v->value()); }
  llvm::Constant* with(const Double* v) const override { return cvalue(v->value()); }

  llvm::Constant* with(const Var* v) const override {
    // Only a name for a function is a constant (and a name for unit, which has no value).
    //
    // A name for anything else is a global whose value is in memory, to be read when code runs.
    // Read here, there is no function for that code to go in. And a global that is held by
    // reference (a record, say) is named by its address, which is not what belongs in a record
    // or an array that names it, or in a global defined as it: those hold such a value in place,
    // so it has to be copied from that address when the definition is evaluated.
    MonoTypePtr vty = requireMonotype(v->type());
    if (!isUnit(vty) && (is<Func>(vty) == nullptr || this->c->lookupVarRef(v->value()) != nullptr)) {
      return nullptr;
    }

    // possible instructions created during compilation
    // remove them otherwise they may become dangling instructions
    llvm::Value* x = this->c->lookupVar(v->value(), vty);
    if (auto* inst = llvm::dyn_cast<llvm::Instruction>(x)) {
      inst->eraseFromParent();
      return nullptr;
    }
    return llvm::dyn_cast<llvm::Constant>(x);
  }

  llvm::Constant* with(const Let*) const override {
    return nullptr;
  }

  llvm::Constant* with(const LetRec*) const override {
    return nullptr;
  }

  llvm::Constant* with(const Fn* v) const override {
    Func* fty = is<Func>(requireMonotype(v->type()));
    if (fty == nullptr) {
      throw annotated_error(*v, "Internal compiler error, not a function type: " + show(v->type()));
    }

    try {
      this->c->pushScope();
      llvm::Function* f = this->c->compileFunction(this->vname, v->varNames(), fty->parameters(), v->body());
      this->c->popScope();
      return f;
    } catch (...) {
      this->c->popScope();
      throw;
    }
  }

  llvm::Constant* with(const App*) const override {
    return nullptr;
  }

  llvm::Constant* with(const Assign*) const override {
    return nullptr;
  }

  llvm::Constant* with(const MkArray* v) const override {
    MonoTypePtr ty  = requireMonotype(v->type());
    auto*      aty = is<Array>(ty);
    if (aty == nullptr) {
      throw annotated_error(*v, "Internal compiler error -- can't make array out of non-array type: " + show(ty));
    }

    Constants cs = switchOf(v->values(), *this);
    for (auto *c : cs) { if (c == nullptr) return nullptr; }

    llvm::Type* elemTy = toLLVM(aty->type(), false);
    llvm::StructType* saty = varArrayType(elemTy, cs.size());
    llvm::StructType* caty = varArrayType(elemTy);
    
    return withContext([&](auto&) {
      return ccast(ptrType(caty),
        // (not a constant: the array can be written to)
        prepgv(new llvm::GlobalVariable(
          *this->c->module(),
          saty,
          false,
          llvm::GlobalVariable::InternalLinkage,
          constArray(this->c->module(), cs, elemTy)
        ))
      );
    });
  }

  llvm::Constant* with(const MkVariant*) const override {
    return nullptr;
  }

  llvm::Constant* with(const MkRecord* v) const override {
    MonoTypePtr mrty = requireMonotype(v->type());
    auto*     rty  = is<Record>(mrty);
    if (rty == nullptr) { throw annotated_error(*v, "Internal compiler error, compiling record without record type: " + show(v) + " :: " + show(v->type())); }

    Constants rcs;
    for (const auto& f : v->fields()) {
      llvm::Constant* c = switchOf(f.second, compileConstExpF(this->c, this->vname+"."+f.first));
      if (c == nullptr) {
        return nullptr;
      }
      // (a unit field has no place in the record's memory, so a value for it would be taken for the next field's)
      if (!isUnit(requireMonotype(f.second->type()))) {
        rcs.push_back(c);
      }
    }

    // for the odd case where all fields are unit (as when a record is not a constant)
    if (rcs.empty()) {
      return cvalue(true);
    }
    return withContext([&](auto&) { return constantRecord(this->c->module(), rcs, rty); });
  }

  llvm::Constant* with(const AIndex*) const override {
    return nullptr;
  }

  llvm::Constant* with(const Case*) const override {
    return nullptr;
  }

  llvm::Constant* with(const Switch*) const override {
    return nullptr;
  }

  llvm::Constant* with(const Proj*) const override {
    return nullptr;
  }

  llvm::Constant* with(const Assump* v) const override {
    return switchOf(v->expr(), *this);
  }

  llvm::Constant* with(const Pack*) const override {
    return nullptr;
  }

  llvm::Constant* with(const Unpack*) const override {
    return nullptr;
  }
private:
  jitcc* c;
};

llvm::Constant* toLLVMConstant(jitcc* c, const std::string& vname, const ExprPtr& e) {
  return switchOf(e, compileConstExpF(c, vname));
}

}

