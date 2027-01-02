
#include <hobbes/eval/func.H>
#include <hobbes/util/llvm.H>
#include <hobbes/eval/cexpr.H>
#include <hobbes/eval/jitcc.H>
#include <hobbes/hobbes.H>
#include <llvm/IR/Attributes.h>
#include <llvm/IR/Constant.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/GlobalVariable.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Value.h>
#include <llvm/IR/ValueHandle.h>
#include <llvm/IR/Verifier.h>
#include <llvm/Support/Casting.h>
#include <llvm/Support/Compiler.h>
#include <llvm/Support/Error.h>
#include <llvm/Target/TargetMachine.h>
#include <cstring>
#include <stdexcept>
#include <unordered_set>
#include <utility>

#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wold-style-cast"
#pragma GCC diagnostic ignored "-Wunused-parameter"
#pragma GCC diagnostic ignored "-Wctor-dtor-privacy"

#if LLVM_VERSION_MAJOR >= 11
#include <hobbes/eval/orcjitcc.H>

#include <cstdio>
#include <cassert>
#include <type_traits>
#include <new>
#include <memory>
#include <limits>
#else
#if LLVM_VERSION_MINOR == 3 or LLVM_VERSION_MINOR == 5
#include <llvm/ExecutionEngine/JIT.h>
#else
#include <llvm/ExecutionEngine/MCJIT.h>
#endif

#if LLVM_VERSION_MINOR >= 8 || LLVM_VERSION_MAJOR == 4 || LLVM_VERSION_MAJOR == 6
#include <llvm/Analysis/BasicAliasAnalysis.h>
#endif

#if LLVM_VERSION_MAJOR == 4 || LLVM_VERSION_MAJOR == 6
#include <llvm/Transforms/Scalar/GVN.h>
#endif
#endif

#include <llvm/Object/ELFObjectFile.h>
#include <llvm/ExecutionEngine/JITEventListener.h>

#pragma GCC diagnostic pop

#if LLVM_VERSION_MAJOR >= 11
namespace {
template <typename T, typename... Ts> struct hasType {
  static constexpr bool value = false;
};

template <typename T, typename H, typename... Ts> struct hasType<T, H, Ts...> {
  static constexpr bool value =
      std::is_same<T, H>::value || hasType<T, Ts...>::value;
};

template <typename... Ts> struct hasDuplication {
  static constexpr bool value = false;
};

template <typename T, typename... Ts> struct hasDuplication<T, Ts...> {
  static constexpr bool value =
      hasType<T, Ts...>::value || hasDuplication<Ts...>::value;
};

template <typename T, typename... Ts> struct IndexByType;

template <typename T, typename... Ts> struct IndexByType<T, T, Ts...> {
  static constexpr int value = 0;
};

template <typename T, typename U, typename... Ts>
struct IndexByType<T, U, Ts...> {
  static constexpr int value = 1 + IndexByType<T, Ts...>::value;
};

template <typename U, typename... Ts> struct VariantLiteTypeMatch {
  static bool act(std::size_t, std::size_t) { return false; }
};

template <typename U, typename T, typename... Ts>
struct VariantLiteTypeMatch<U, T, Ts...> {
  static bool act(std::size_t N, std::size_t tag) {
    if (tag == (N - sizeof...(Ts) - 1U)) {
      return std::is_same<U, T>::value;
    } else {
      return VariantLiteTypeMatch<U, Ts...>::act(N, tag);
    }
  }
};

template <typename... Ts> struct VariantLiteDeletor {
  static void act(std::size_t, std::size_t, void *) {}
};

template <typename T, typename... Ts> struct VariantLiteDeletor<T, Ts...> {
  static void act(std::size_t N, std::size_t tag, void *storage) {
    if (tag == (N - sizeof...(Ts) - 1)) {
      reinterpret_cast<T *>(storage)->~T();
    } else {
      VariantLiteDeletor<Ts...>::act(N, tag, storage);
    }
  }
};

template <typename... Ts> struct VariantLiteCopyCreator {
  static void act(std::size_t, std::size_t, void *, const void *) {}
};

template <typename T, typename... Ts> struct VariantLiteCopyCreator<T, Ts...> {
  static void act(std::size_t N, std::size_t other_tag, void *this_storage,
                  const void *other_storage) {
    if (other_tag == (N - sizeof...(Ts) - 1)) {
      new (this_storage) T(*reinterpret_cast<const T *>(other_storage));
    } else {
      VariantLiteCopyCreator<Ts...>::act(N, other_tag, this_storage,
                                         other_storage);
    }
  }
};

template <typename... Ts> struct VariantLiteMoveCreator {
  static void act(std::size_t, std::size_t, void *, const void *) {}
};

template <typename T, typename... Ts> struct VariantLiteMoveCreator<T, Ts...> {
  static void act(std::size_t N, std::size_t other_tag, void *this_storage,
                  const void *other_storage) {
    if (other_tag == (N - sizeof...(Ts) - 1)) {
      new (this_storage)
          T(std::move(*reinterpret_cast<const T *>(other_storage)));
    } else {
      VariantLiteMoveCreator<Ts...>::act(N, other_tag, this_storage,
                                         other_storage);
    }
  }
};

template <typename... Ts> struct VariantLite {
  static constexpr std::size_t N = sizeof...(Ts);

  static_assert(N > 0, "");
  static_assert(not hasDuplication<Ts...>::value, "");

  VariantLite() = default;

  template <typename T> VariantLite(T t) {
    static_assert(hasType<T, Ts...>::value, "");
    new (&storage) T(std::move(t));
    tag = IndexByType<T, Ts...>::value;
  }

  VariantLite(const VariantLite &rhs) {
    tag = rhs.tag;
    if (isValid()) {
      VariantLiteCopyCreator<Ts...>::act(N, rhs.tag, &storage, &rhs.storage);
    }
  }

  VariantLite &operator=(const VariantLite &rhs) & {
    if (isValid()) {
      VariantLiteDeletor<Ts...>::act(N, tag, &storage);
    }
    tag = rhs.tag;
    if (isValid()) {
      VariantLiteCopyCreator<Ts...>::act(N, rhs.tag, &storage, &rhs.storage);
    }
    return *this;
  }

  VariantLite(VariantLite &&rhs) noexcept {
    tag = rhs.tag;
    if (isValid()) {
      VariantLiteMoveCreator<Ts...>::act(N, rhs.tag, &storage, &rhs.storage);
    }
  }

  VariantLite &operator=(VariantLite &&rhs) & noexcept {
    if (isValid()) {
      VariantLiteDeletor<Ts...>::act(N, tag, &storage);
    }
    tag = rhs.tag;
    if (isValid()) {
      VariantLiteMoveCreator<Ts...>::act(N, rhs.tag, &storage, &rhs.storage);
    }
    return *this;
  }

  template <typename T> VariantLite &operator=(T t) {
    static_assert(hasType<T, Ts...>::value, "");
    if (isValid()) {
      VariantLiteDeletor<Ts...>::act(N, tag, &storage);
    }
    new (&storage) T(std::move(t));
    tag = IndexByType<T, Ts...>::value;
    return *this;
  }

  ~VariantLite() {
    if (isValid()) {
      VariantLiteDeletor<Ts...>::act(N, tag, &storage);
    }
  }

  bool isValid() const { return tag != InvalidTag; }

  template <typename T> T *get() {
    static_assert(hasType<T, Ts...>::value, "");
    if (isValid() && VariantLiteTypeMatch<T, Ts...>::act(N, tag)) {
      return reinterpret_cast<T *>(&storage);
    }
    return nullptr;
  }

private:
  static constexpr std::size_t InvalidTag =
      std::numeric_limits<std::size_t>::max();

  std::aligned_union_t<0, Ts...> storage;
  std::size_t tag = InvalidTag;
};

[[nodiscard]] llvm::Function *createFnDecl(llvm::Function *f, llvm::Module &m,
                                            llvm::StringRef name) {
  if (f->getReturnType() == hobbes::boolType()) {
#if LLVM_VERSION_MAJOR < 16
    f->addAttribute(llvm::AttributeList::ReturnIndex, llvm::Attribute::ZExt);
#else
    f->addRetAttr(llvm::Attribute::ZExt);
#endif
  }
  if (f->getName() != name) {
    f->eraseFromParent();
    return m.getFunction(name);
  }
  return f;
}

[[nodiscard]] llvm::GlobalVariable *
createGVDecl(llvm::GlobalVariable *gv, llvm::Module &m, llvm::StringRef name) {
  if (gv->getName() != name) {
    gv->eraseFromParent();
    return m.getGlobalVariable(name);
  }
  return gv;
}
} // namespace
#endif

namespace hobbes {
#if LLVM_VERSION_MAJOR >= 11
class ConstantList {
  using VarDeclFnTy = std::function<llvm::GlobalVariable *(llvm::Module &)>;
  enum class Ty : std::int8_t {
    Function,
    GlobalVar,
    Array,
    HasPointerRep,
    Other,
  };
  struct Constant {
    // function is a constant
    // globalvariable returned by a function
    VariantLite<VarDeclFnTy, llvm::Constant *> value;
    Ty ty = Ty::Other;
  };
  llvm::StringMap<Constant> constants;

  // the function that a name defined as a function stands for
  struct FnDecl {
    std::string name;
    llvm::FunctionType *type = nullptr;
  };
  llvm::StringMap<FnDecl> fnDecls;

public:
  ConstantList() = default;
  ConstantList(const ConstantList &) = delete;
  ConstantList(ConstantList &&) = delete;
  ConstantList &operator=(const ConstantList &) = delete;
  ConstantList &operator=(ConstantList &&) = delete;
  ~ConstantList() = default;

  [[nodiscard]] bool contains(llvm::StringRef name) const {
    return constants.find(name) != constants.end();
  }

  /// The function that \p name was defined as (f = g), or nothing
  [[nodiscard]] std::string fnAliasTarget(llvm::StringRef name) const {
    const auto fd = fnDecls.find(name);
    return fd == fnDecls.end() ? std::string() : fd->second.name;
  }

  void storeFnAddr(const std::string &name, llvm::Constant *funcAddr);
  void createGVDef(const std::string &name, llvm::Module &m,
                   llvm::Constant *initVal, const MonoTypePtr &mtype);

  /// Gets constant by generating load inst or possibly recreating decl
  [[nodiscard]] llvm::Value *loadConstant(llvm::StringRef name,
                                           llvm::Module &m,
                                           llvm::IRBuilder<> &builder);
};

void ConstantList::storeFnAddr(const std::string &name,
                               llvm::Constant *funcAddr) {
  constants[name] = Constant{.value = funcAddr, .ty = Ty::Function};

  // A name defined as another function (f = g) is given here as that function
  // in the module being made. The module goes to the JIT when it is compiled,
  // so the name is kept as the function's own name and type, to declare it in
  // whichever module the name is used from.
  if (const auto *f = llvm::dyn_cast<llvm::Function>(funcAddr)) {
    fnDecls[name] = FnDecl{f->getName().str(), f->getFunctionType()};
  } else {
    fnDecls.erase(name);
  }
}

void ConstantList::createGVDef(const std::string &name, llvm::Module &m,
                               llvm::Constant *initVal,
                               const MonoTypePtr &mtype) {
  llvm::Type *type = toLLVM(mtype);
  // A record or tuple that is defined as a constant is still one that can be
  // written to (r.f <- x), so it is initialized data and not a constant: in
  // read-only memory, the write is a fault.
  const bool isConstant = !isLargeType(mtype);
  new llvm::GlobalVariable(m, type, isConstant,
                           llvm::GlobalVariable::ExternalLinkage, initVal,
                           name);

  const auto vf = [&, type, name, isConstant](llvm::Module &m) -> llvm::GlobalVariable * {
    return createGVDecl(
        prepgv(new llvm::GlobalVariable(m, type, isConstant,
                                        llvm::GlobalVariable::ExternalLinkage,
                                        /*initializer=*/nullptr, name)),
        m, name);
  };
  const auto tf = [&mtype] {
    if (is<Array>(mtype) != nullptr) {
      return Ty::Array;
    }
    if (hasPointerRep(mtype)) {
      return Ty::HasPointerRep;
    }
    return Ty::Other;
  };

  constants[name] = Constant{
      .value = VarDeclFnTy(vf),
      .ty = tf(),
  };
}

llvm::Value *ConstantList::loadConstant(llvm::StringRef name, llvm::Module &m,
                                        llvm::IRBuilder<> &builder) {
  const auto it = constants.find(name);
  if (it == constants.end()) {
    return nullptr;
  }

  if (it->second.ty == Ty::Function) {
    const auto fd = fnDecls.find(name);
    if (fd != fnDecls.end()) {
      return withContext([&](auto &) -> llvm::Value * {
        return m.getOrInsertFunction(fd->second.name, fd->second.type).getCallee();
      });
    }
    return *it->second.value.get<llvm::Constant *>();
  }

  return withContext([&](auto &) -> llvm::Value * {
    auto *g = llvm::cast<llvm::GlobalVariable>(
        static_cast<llvm::Value *>((*it->second.value.get<VarDeclFnTy>())(m)));

    switch (it->second.ty) {
    case Ty::Array:
#if LLVM_VERSION_MAJOR < 16
      return builder.CreateLoad(g);
#else
      return builder.CreateLoad(g->getValueType(), g);
#endif
    case Ty::HasPointerRep:
      return g;
    default:
      return builder.CreateAlignedLoad(g->getValueType(), g,
                                       llvm::MaybeAlign(8));
    }
  });
}

class VTEnv {
public:
  using FnDeclFnTy = std::function<llvm::Function *(llvm::Module &)>;

private:
  using ValOrFnTy = VariantLite<FnDeclFnTy, llvm::WeakTrackingVH>;
  using VarBindingStack = llvm::SmallVector<llvm::StringMap<ValOrFnTy>, 8>;
  VarBindingStack vtenv;

public:
  VTEnv() = default;
  VTEnv(const VTEnv &) = delete;
  VTEnv(VTEnv &&) = delete;
  VTEnv &operator=(const VTEnv &) = delete;
  VTEnv &operator=(VTEnv &&) = delete;
  ~VTEnv() = default;

  [[nodiscard]] bool contains(llvm::StringRef name) const {
    return std::any_of(vtenv.rbegin(), vtenv.rend(), [name](const auto &vb) {
      return vb.find(name) != vb.end();
    });
  }

  /// Gets \p name by looking up from inner to outer scope
  ///
  /// Possibly recreating decl
  [[nodiscard]] llvm::Value *getOrCreateDecl(llvm::StringRef name, llvm::Module &m);

  /// Adds \p name to current scope
  void add(llvm::StringRef name, llvm::Value *v) {
    // do not allow value overwritten function prototype
    // otherwise some decls will not created correctly
    if (this->vtenv.back().find(name) == this->vtenv.back().end()) {
      this->vtenv.back()[name] = llvm::WeakTrackingVH(v);
    }
  }

  /// Adds function \p name to current scope
  ///
  /// It stores function prototype for decl recreating
  void add(const std::string &name, FnDeclFnTy f) {
    this->vtenv.back()[name] = FnDeclFnTy(
        [name, f = std::move(f)](llvm::Module &m) -> llvm::Function * {
          return createFnDecl(f(m), m, name);
        });
  }

  /// Is \p name bound in the current (innermost) scope?
  [[nodiscard]] bool containsInCurrentScope(llvm::StringRef name) const {
    return this->vtenv.back().find(name) != this->vtenv.back().end();
  }

  /// Removes \p name from the current scope (no-op if it isn't bound there)
  void removeFromCurrentScope(llvm::StringRef name) { this->vtenv.back().erase(name); }

  /// Create a new inner scope
  void pushScope() { vtenv.emplace_back(); }

  /// Destroys the inner scope
  // (never the first one, that the globals of a module are bound in: a
  // compilation that jitcc::abandonInterruptedWork closed the scopes of, and
  // that then carries on, closes them again)
  void popScope() { if (vtenv.size() > 1) { vtenv.pop_back(); } }

  /// How many scopes are open
  [[nodiscard]] size_t depth() const { return vtenv.size(); }
};

llvm::Value *VTEnv::getOrCreateDecl(llvm::StringRef name, llvm::Module &m) {
  for (auto vb = vtenv.rbegin(); vb != vtenv.rend(); ++vb) {
    const auto it = vb->find(name);
    if (it == vb->end()) {
      continue;
    }

    if (auto *const f = it->second.get<FnDeclFnTy>()) {
      return (*f)(m);
    }

    auto *p = it->second.get<llvm::WeakTrackingVH>();
    if (!p->pointsToAliveValue()) {
      throw std::runtime_error((name + " has been invalidated").str());
    }
    return *p;
  }
  return nullptr;
}

class Globals {
private:
  using FnDeclFnTy = std::function<llvm::Function *(llvm::Module &)>;
  using VarDeclFnTy = std::function<llvm::GlobalVariable *(llvm::Module &)>;
  llvm::StringMap<VariantLite<FnDeclFnTy, VarDeclFnTy>> globals;

  [[nodiscard]] bool isFunc(decltype(globals)::iterator it) const {
    return it->second.get<FnDeclFnTy>() != nullptr;
  }

public:
  Globals() = default;
  Globals(const Globals &) = delete;
  Globals(Globals &&) = delete;
  Globals &operator=(const Globals &) = delete;
  Globals &operator=(Globals &&) = delete;
  ~Globals() = default;

  [[nodiscard]] bool contains(llvm::StringRef name) const {
    return globals.find(name) != globals.end();
  }

  /// Forgets \p name (no-op if it isn't registered)
  void remove(llvm::StringRef name) { globals.erase(name); }

  /// Registers \p name as a second name for what is registered as \p decl
  void alias(llvm::StringRef name, llvm::StringRef decl) {
    globals[name] = globals.lookup(decl);
  }

  /// Gets a global variable \p name by possibly recreating decl in current
  /// module
  [[nodiscard]] llvm::GlobalVariable *getOrCreateVarDecl(llvm::StringRef name,
                                                          llvm::Module &m);
  /// Gets a global function \p name by possibly recreating decl in current
  /// module
  [[nodiscard]] llvm::Function *getOrCreateFuncDecl(llvm::StringRef name,
                                                     llvm::Module &m);

  /// Creates a global variable decl for \p name with type \p ty
  ///
  /// It stores variable prototype for decl recreating
  void add(const std::string &name, llvm::Type *ty);
  /// Creates a global function decl for \p name with type \p ty if \p existingF
  /// is null
  ///
  /// It stores function prototype for decl recreating
  // ('argExts' is how a call to a C++ function widens each argument it passes,
  //  and is empty for a function that expects nothing of its caller)
  void add(const std::string &name, llvm::FunctionType *ty, const IntExtensions &argExts = IntExtensions());
};

llvm::GlobalVariable *Globals::getOrCreateVarDecl(llvm::StringRef name,
                                                  llvm::Module &m) {
  const auto it = globals.find(name);
  if (it == globals.end() || isFunc(it)) {
    return nullptr;
  }

  auto *p = (*it->second.get<VarDeclFnTy>())(m);
  return llvm::cast<llvm::GlobalVariable>(static_cast<llvm::Value *>(p));
}

llvm::Function *Globals::getOrCreateFuncDecl(llvm::StringRef name,
                                             llvm::Module &m) {
  const auto it = globals.find(name);
  if (it == globals.end() || !isFunc(it)) {
    return nullptr;
  }

  auto *p = (*it->second.get<FnDeclFnTy>())(m);
  return llvm::cast<llvm::Function>(static_cast<llvm::Value *>(p));
}

void Globals::add(const std::string &name, llvm::Type *ty) {
  globals[name] = VarDeclFnTy([ty, name](llvm::Module &m) {
    return createGVDecl(
        prepgv(new llvm::GlobalVariable(m, ty, /*isConstant=*/false,
                                        llvm::GlobalValue::ExternalLinkage,
                                        /*initializer=*/nullptr, name),
               sizeof(void *)),
        m, name);
  });
}

void Globals::add(const std::string &name, llvm::FunctionType *ty, const IntExtensions &argExts) {
  globals[name] = FnDeclFnTy([ty, name, argExts](llvm::Module &m) {
    llvm::Function *f = llvm::Function::Create(ty, llvm::Function::ExternalLinkage, name, m);
    extendParameters(f, argExts);
    return createFnDecl(f, m, name);
  });
}
#endif

// this should be moved out of here eventually
bool isFileType(const MonoTypePtr&);

#if (LLVM_VERSION_MINOR >= 6 || LLVM_VERSION_MAJOR == 4 || LLVM_VERSION_MAJOR == 6 || LLVM_VERSION_MAJOR >= 8) && LLVM_VERSION_MAJOR < 11
class jitmm : public llvm::SectionMemoryManager {
public:
  explicit jitmm(jitcc * jit) : jit(jit) {}

  // link symbols across modules :T
  uint64_t getSymbolAddress(const std::string& n) override {
    if (uint64_t laddr = reinterpret_cast<uint64_t>(this->jit->getSymbolAddress(n))) {
      return laddr;
    }
    if (!n.empty() && n[0] == '_') {
      uint64_t sv = reinterpret_cast<uint64_t>(this->jit->getSymbolAddress(n.substr(1)));
      if (sv != 0U) return sv;
    }
    if (uint64_t baddr = llvm::SectionMemoryManager::getSymbolAddress(n)) {
      return baddr;
    } else {
      throw std::runtime_error("Internal error, can't resolve symbol: " + n);
    }
  }

private:
  jitcc* jit;
};
#endif

#if LLVM_VERSION_MAJOR >= 11
jitcc::jitcc(const TEnvPtr& tenv)
    : tenv(tenv), vtenv(std::make_unique<VTEnv>()), ignoreLocalScope(false),
      globals(std::make_unique<Globals>()), globalData(32768 /* min global page size = 32K */),
      constants(std::make_unique<ConstantList>()) {
  llvm::InitializeNativeTarget();
  llvm::InitializeNativeTargetAsmParser();
  llvm::InitializeNativeTargetAsmPrinter();

  this->orcjit = std::make_unique<ORCJIT>();

  // allocate an IR builder with an initial dummy basic-block to write into
  this->irbuilder = withContext([](llvm::LLVMContext& c) {
      auto r = std::make_unique<llvm::IRBuilder<>>(c);
      r->SetInsertPoint(llvm::BasicBlock::Create(c, "dummy"));
      return r;
  });

  // make sure we've always got one frame for variable defs
  this->pushScope();
}

jitcc::~jitcc() {
  // release low-level functions
  for (const auto& f : this->fenv) {
    delete f.second;
  }
}
#else

jitcc::jitcc(const TEnvPtr& tenv) :
  tenv(tenv),
  ignoreLocalScope(false),
  globalData(32768 /* min global page size = 32K */)
{
  llvm::InitializeNativeTarget();
  llvm::InitializeNativeTargetAsmParser();
  llvm::InitializeNativeTargetAsmPrinter();

  // allocate an IR builder with an initial dummy basic-block to write into
  this->irbuilder = withContext([](llvm::LLVMContext& c) {
      auto r = std::make_unique<llvm::IRBuilder<>>(c);
      r->SetInsertPoint(llvm::BasicBlock::Create(c, "dummy"));
      return r;
  });

  // make sure we've always got one frame for variable defs
  this->vtenv.push_back(VarBindings());

#if LLVM_VERSION_MINOR == 3 or LLVM_VERSION_MINOR == 5
  // for older LLVM versions, we create one module and an execution engine ahead of time
  this->eengine = makeExecutionEngine(module(), 0);

#if LLVM_VERSION_MINOR >= 5
  this->fpm = new llvm::legacy::FunctionPassManager(module());
  this->fpm->add(new llvm::DataLayoutPass(*this->eengine->getDataLayout()));
#else
  this->fpm = new llvm::FunctionPassManager(module());
  this->fpm->add(new llvm::DataLayout(*this->eengine->getDataLayout()));
#endif
  this->fpm->add(llvm::createBasicAliasAnalysisPass());
  this->fpm->add(llvm::createInstructionCombiningPass());
  this->fpm->add(llvm::createReassociatePass());
  this->fpm->add(llvm::createGVNPass());
  this->fpm->add(llvm::createCFGSimplificationPass());
  this->fpm->add(llvm::createTailCallEliminationPass());
  this->fpm->doInitialization();
#endif
}

jitcc::~jitcc() {
  // release low-level functions
  for (auto f : this->fenv) {
    delete f.second;
  }

  // release LLVM resources
#if LLVM_VERSION_MINOR >= 6 || LLVM_VERSION_MAJOR == 4 || LLVM_VERSION_MAJOR == 6 || LLVM_VERSION_MAJOR >= 8
  for (auto ee : this->eengines) {
    delete ee;
  }
  delete this->currentModule;
#elif LLVM_VERSION_MINOR == 3 or LLVM_VERSION_MINOR == 5
  delete this->eengine;
#endif
}
#endif

const TEnvPtr& jitcc::typeEnv() const {
  return this->tenv;
}

llvm::IRBuilder<>* jitcc::builder() const {
  return this->irbuilder.get();
}

#if LLVM_VERSION_MAJOR >= 11
llvm::Module *jitcc::module() {
  if (this->currentModule == nullptr) {
    this->currentModule = withContext([](llvm::LLVMContext &c) {
      static std::atomic_int mc{};
      return std::make_unique<llvm::Module>("jitModule" + std::to_string(mc++), c);
    });
  }
  return this->currentModule.get();
}
#else
llvm::Module* jitcc::module() {
  if (this->currentModule == nullptr) {
    this->currentModule = withContext([this](llvm::LLVMContext& c) {
      return new llvm::Module("jitModule" + str::from(this->modules.size()), c);
    });
    this->modules.push_back(this->currentModule);
  }
  return this->currentModule;
}
#endif

#if LLVM_VERSION_MAJOR >= 11
void* jitcc::getMachineCode(llvm::Function* f, llvm::JITEventListener* /*listener*/) {
  const std::string fname = f->getName().str();
  auto sym = orcjit->lookup(fname);
  if (auto e = sym.takeError()) {
    llvm::consumeError(std::move(e));
  } else {
#if LLVM_VERSION_MAJOR < 16
    return llvm::jitTargetAddressToPointer<void*>(sym->getAddress());
#else
    return sym->toPtr<void*>();
#endif
  }

  withContext([&](auto&) {
    const std::string name = this->currentModule->getName().str();
    if (auto e = orcjit->addModule(std::move(this->currentModule))) {
      llvm::logAllUnhandledErrors(std::move(e), llvm::errs());
      throw std::runtime_error("cannot add module " + name);
    }
  });

  sym = orcjit->lookup(fname);
  if (auto e = sym.takeError()) {
    logAllUnhandledErrors(std::move(e), llvm::errs());
    throw std::runtime_error(
        "Internal compiler error, no current module and no machine code for (" + fname + ")");
  }

#if LLVM_VERSION_MAJOR < 16
  return llvm::jitTargetAddressToPointer<void*>(sym->getAddress());
#else
  return sym->toPtr<void*>();
#endif
}
#else
void* jitcc::getSymbolAddress(const std::string& vn) {
  // do we have a global with this name?
  auto gd = this->globals.find(vn);
  if (gd != this->globals.end()) {
    return gd->second.value;
  }

  // do we have a compiled function with this name?
#if LLVM_VERSION_MAJOR == 6 || LLVM_VERSION_MAJOR >= 8
  for (auto ee : this->eengines) {
    if (ee->FindFunctionNamed(vn) || ee->FindGlobalVariableNamed(vn)) {
      if (uint64_t faddr = ee->getFunctionAddress(vn)) {
        return reinterpret_cast<void*>(faddr);
      }
    }
  }
#elif LLVM_VERSION_MINOR >= 6 || LLVM_VERSION_MAJOR == 4
  for (auto ee : this->eengines) {
    if (uint64_t faddr = ee->getFunctionAddress(vn)) {
      return reinterpret_cast<void*>(faddr);
    }
  }
#endif

  // shrug
  return 0;
}

void jitcc::dump() const {
  for (auto m : this->modules) {
#if LLVM_VERSION_MAJOR == 6 || LLVM_VERSION_MAJOR >= 8
    m->print(llvm::dbgs(), nullptr, /*ShouldPreserveUseListOrder=*/false, /*IsForDebug=*/true);
#else
    m->dump();
#endif
  }
}

void* jitcc::getMachineCode(llvm::Function* f, llvm::JITEventListener* listener) {
#if LLVM_VERSION_MINOR >= 6 || LLVM_VERSION_MAJOR == 4 || LLVM_VERSION_MAJOR == 6 || LLVM_VERSION_MAJOR >= 8
  // try to get the machine code for this function out of an existing compiled module
  for (auto ee : this->eengines) {
    if (void* pf = ee->getPointerToFunction(f)) {
      return pf;
    }
  }

  // we've never seen this function, it must be in the current module
  if (!this->currentModule) {
    throw std::runtime_error("Internal compiler error, can't derive machine code for unknown function");
  }

  // make a new execution engine out of this module (finalizing the module)
  std::string err;
  llvm::ExecutionEngine* ee = makeExecutionEngine(this->currentModule, reinterpret_cast<llvm::SectionMemoryManager*>(new jitmm(this)));

  if (listener) {
    ee->RegisterJITEventListener(listener);
  }

  // set up the function optimization pipeline for this module
  llvm::legacy::FunctionPassManager fpm(this->currentModule);

#if LLVM_VERSION_MINOR == 6
  this->currentModule->setDataLayout(ee->getDataLayout());
  fpm.add(llvm::createBasicAliasAnalysisPass());
#elif LLVM_VERSION_MINOR == 7
  this->currentModule->setDataLayout(*ee->getDataLayout());
  fpm.add(llvm::createBasicAliasAnalysisPass());
#else // LLVM_VERSION_MINOR >= 8
  this->currentModule->setDataLayout(ee->getDataLayout());
#endif
#if LLVM_VERSION_MAJOR >= 8
  // todo: smunix: what do we substitute this with?
#else
  fpm.add(llvm::createInstructionCombiningPass());
#endif
  fpm.add(llvm::createReassociatePass());
#if LLVM_VERSION_MAJOR == 6 || LLVM_VERSION_MAJOR >= 8
  fpm.add(llvm::createNewGVNPass());
#else
  fpm.add(llvm::createGVNPass());
#endif
  fpm.add(llvm::createCFGSimplificationPass());
  fpm.add(llvm::createTailCallEliminationPass());
  fpm.doInitialization();

  // optimize the module
  for (auto mf = this->currentModule->begin(); mf != this->currentModule->end(); ++mf) {
    fpm.run(*mf);
  }

  // may apply FunctionInliningPass depends upon some "scores"
  maybeInlineFunctionsIn(*this->currentModule);

  // but we can still get at it through its execution engine
  this->eengines.push_back(ee);
  ee->finalizeObject();

  // now we can't touch this module again
  this->currentModule = 0;

  // and _now_ we must be able to get machine code for this function
  void* pf = ee->getPointerToFunction(f);

  if (listener) {
    ee->UnregisterJITEventListener(listener);
  }

  if (!pf) {
    throw std::runtime_error("Internal error, failed to derive machine code from head module");
  }

  return pf;
#elif LLVM_VERSION_MINOR == 3 or LLVM_VERSION_MINOR == 5
  // apply module-level optimizations
  this->mpm->run(*this->currentModule);

  if (listener) {
    this->eengine->RegisterJITEventListener(listener);
  }

  void* pf = this->eengine->getPointerToFunction(f);

  if (listener) {
    this->eengine->UnregisterJITEventListener(listener);
  }

  if (pf) {
    return pf;
  } else {
    throw std::runtime_error("Internal error, failed to derive machine code for function");
  }
#endif
}
#endif

#if LLVM_VERSION_MINOR >= 7 || LLVM_VERSION_MAJOR == 4 || LLVM_VERSION_MAJOR == 6 || LLVM_VERSION_MAJOR >= 8
// get the machine code produced for a given expression
// (there must be a simpler way)
class LenWatch : public llvm::JITEventListener {
public:
  std::string fname;
  size_t sz;
  explicit LenWatch(const std::string &fname) : fname(fname), sz(0) {}
  size_t size() const { return this->sz; }
#if LLVM_VERSION_MAJOR >= 8
  void notifyObjectLoaded(ObjectKey, const llvm::object::ObjectFile &o, const llvm::RuntimeDyld::LoadedObjectInfo &) override {
#else
  void NotifyObjectEmitted(const llvm::object::ObjectFile& o, const llvm::RuntimeDyld::LoadedObjectInfo&) override {
#endif
    for (auto s : o.symbols()) {
      const auto* esr = reinterpret_cast<const llvm::object::ELFSymbolRef*>(&s);

      if (esr != nullptr) {
        auto nr = esr->getName();
        if (nr) {
          std::string n(nr.get().data(), nr.get().size());
          if (n == this->fname) {
            this->sz = esr->getSize();
          }
        }
      }
    }
  }
};
#elif LLVM_VERSION_MINOR == 6
// get the machine code produced for a given expression
// (there must be a simpler way)
class LenWatch : public llvm::JITEventListener {
public:
  std::string fname;
  size_t sz;
  LenWatch(const std::string& fname) : fname(fname), sz(0) { }
  size_t size() const { return this->sz; }
  void NotifyObjectEmitted(const llvm::object::ObjectFile& o, const llvm::RuntimeDyld::LoadedObjectInfo&) {
    for (auto s : o.symbols()) {
      llvm::StringRef nm;
      if (s.getName(nm)) {
        size_t ssz;
        if (nm.str() == this->fname && s.getSize(ssz)) {
          this->sz = ssz;
        }
      }
    }
  }
};
#elif LLVM_VERSION_MINOR == 3 or LLVM_VERSION_MINOR == 5
class LenWatch {
public:
  LenWatch(const std::string& fname) : fname(fname), sz(0) { }
  size_t size() const { return this->sz; }
  virtual ~LenWatch() { }
  virtual void NotifyFunctionEmitted(const llvm::Function& f, void*, size_t sz, const llvm::JITEventListener::EmittedFunctionDetails&) {
    if (f.getName().str() == this->fname) {
      this->sz = sz;
    }
  }
  virtual void NotifyFreeingMachineCode(void*) { }
  virtual void NotifyObjectEmitted(const llvm::ObjectImage&) { }
  virtual void NotifyFreeingObject(const llvm::ObjectImage&) { }
private:
  std::string fname;
  size_t sz;
};
#endif

jitcc::bytes jitcc::machineCodeForExpr(const ExprPtr& e) {
  std::string     fname = ".asm" + freshName();
  LenWatch        lenwatch(fname);
  llvm::Function* af = compileFunction(fname, str::seq(), MonoTypes(), e);
  void*           f  = getMachineCode(af, reinterpret_cast<llvm::JITEventListener*>(&lenwatch));
  bytes           r  = bytes(reinterpret_cast<uint8_t*>(f), reinterpret_cast<uint8_t*>(f) + lenwatch.size());

  releaseMachineCode(f);
  return r;
}

std::string jitcc::verifyCodeForExpr(const ExprPtr& e) {
  return verifyCodeForFn(str::seq(), MonoTypes(), e);
}

std::string jitcc::verifyCodeForFn(const str::seq& names, const MonoTypes& tys, const ExprPtr& e) {
  // lowering one expression can add several functions (one per lambda, match
  // and recursive binding in it), and only the new ones are to be checked and
  // taken out; drained definitions waiting for their machine code share the
  // module and have to stay
  llvm::Module* m = module();
  std::unordered_set<const llvm::Function*> before;
  for (const auto& f : *m) {
    before.insert(&f);
  }

  // on the way out whether or not lowering finished (a failure backs out the
  // function it was writing, but not the ones it had finished inside it)
  struct Discard {
    jitcc*                                           c;
    llvm::Module*                                    m;
    const std::unordered_set<const llvm::Function*>& before;

    // a global initializer can make machine code mid-lowering, after which
    // the module belongs to the JIT and is no longer ours to read or edit
    bool stillOurs() const {
#if LLVM_VERSION_MAJOR >= 11
      return c->currentModule.get() == m;
#else
      return c->currentModule == m;
#endif
    }

    ~Discard() {
      if (!stillOurs()) return;
      std::vector<llvm::Function*> added;
      for (auto& f : *m) {
        if (before.count(&f) == 0) added.push_back(&f);
      }
      withContext([&](auto&) {
        // drop the bodies first, since they may call each other
        for (auto* f : added) {
          f->deleteBody();
          f->removeDeadConstantUsers();
        }
        for (auto* f : added) {
          c->discardFunction(f);
        }
      });
    }
  } discard{this, m, before};

  compileFunction(".verify" + freshName(), names, tys, e);

  std::string r;
  if (discard.stillOurs()) {
    llvm::raw_string_ostream out(r);
    for (const auto& f : *m) {
      if (before.count(&f) == 0 && !f.isDeclaration()) {
        llvm::verifyFunction(f, &out);
      }
    }
    out.flush();
  }
  return r;
}

#if LLVM_VERSION_MAJOR >= 11
bool jitcc::isDefined(const std::string& vn) const {
  if (this->globals->contains(vn)) {
    return true;
  }
  if (this->constants->contains(vn)) {
    return true;
  }
  if (lookupOp(vn) != nullptr) {
    return true;
  }
  if (this->vtenv->contains(vn)) {
    return true;
  }
  return false;
}
#else
bool jitcc::isDefined(const std::string& vn) const {
  if (this->globals.find(vn) != this->globals.end()) {
    return true;
  } else if (this->constants.find(vn) != this->constants.end()) {
    return true;
  } else if (lookupOp(vn) != 0) {
    return true;
  } else {
    for (const auto& vb : this->vtenv) {
      if (vb.find(vn) != vb.end()) {
        return true;
      }
    }
    return false;
  }
}
#endif

llvm::Value* jitcc::compile(const ExprPtr& exp) {
  return toLLVM(this, exp);
}

llvm::Value* jitcc::compile(const std::string& vname, const ExprPtr& exp) {
  return toLLVM(this, vname, exp);
}

void jitcc::bindInstruction(const std::string& vn, op* f) {
  this->fenv[vn] = f;
}

op* jitcc::lookupOp(const std::string& vn) const {
  auto f = this->fenv.find(vn);
  return (f == this->fenv.end()) ? 0 : f->second;
}

#if LLVM_VERSION_MAJOR >= 11
void jitcc::bindGlobal(const std::string &vn, const MonoTypePtr &ty, void *x, const std::vector<bool> &unsignedShortArgs) {
  void *value = x;
  if (const Func *fty = is<Func>(ty)) {
    withContext([&](auto &) {
      // a C++ function may rely on its caller to have widened the arguments
      // that are narrower than a register
      this->globals->add(
          vn, llvm::cast<llvm::FunctionType>(toLLVM(ty, /*asArg=*/false)),
          argumentExtensions(fty->parameters(), unsignedShortArgs));
    });
    llvm::cantFail(orcjit->addExternalCallableSymbol(vn, value));
  } else {
    if (hasPointerRep(ty) || isFileType(ty)) {
      void **p =
          reinterpret_cast<void **>(this->globalData.malloc(sizeof(void *)));
      *p = x;
      value = p;
    }

    withContext([&](auto &) {
      return this->globals->add(vn, toLLVM(ty, /*asArg=*/true));
    });
    llvm::cantFail(orcjit->addExternalNonCallableSymbol(vn, value));
  }
}
#else
void jitcc::bindGlobal(const std::string& vn, const MonoTypePtr& ty, void* x, const std::vector<bool>&) {
  Global g;
  g.type  = ty;
  g.value = x;
  if (is<Func>(ty)) {
    g.ref.fn =
      llvm::Function::Create(
        reinterpret_cast<llvm::FunctionType*>(toLLVM(ty)),
        llvm::Function::ExternalLinkage,
        vn,
        this->module()
      );

#if LLVM_VERSION_MINOR == 3 or LLVM_VERSION_MINOR == 5
    this->eengine->addGlobalMapping(g.ref.fn, x);
#endif
  } else {
    if (hasPointerRep(ty) || isFileType(ty)) {
      void** p = reinterpret_cast<void**>(this->globalData.malloc(sizeof(void*)));
      *p = x;
      g.value = p;
    }

    g.ref.var = prepgv(new llvm::GlobalVariable(
                         *module(),
                         toLLVM(ty, true),
                         false,
                         llvm::GlobalValue::ExternalLinkage,
                         0,
                         vn
                       ),
                       sizeof(void*));

#if LLVM_VERSION_MINOR == 3 or LLVM_VERSION_MINOR == 5
  this->eengine->addGlobalMapping(g.ref.var, g.value);
#endif
  }
  this->globals[vn] = g;
}
#endif

#if LLVM_VERSION_MAJOR < 11
llvm::Value* jitcc::maybeRefGlobalV(llvm::Value* v) {
  llvm::Module* thisMod = module();

  if (auto f = llvm::dyn_cast<llvm::Function>(v)) {
    if (f->getParent() == thisMod) {
      return f;
    } else {
      return externDecl(f, thisMod);
    }
  } else if (auto gv = llvm::dyn_cast<llvm::GlobalVariable>(v)) {
    if (gv->getParent() == thisMod) {
      return v;
    } else if (llvm::GlobalVariable *rgv =
                   thisMod->getGlobalVariable(gv->getName())) {
      return rgv;
    } else {
      return new llvm::GlobalVariable(*thisMod, gv->getType()->getElementType(), gv->isConstant(), llvm::GlobalVariable::ExternalLinkage, 0, gv->getName());
    }
  } else {
    return v;
  }
}
#endif

#if LLVM_VERSION_MAJOR >= 11
llvm::GlobalVariable* jitcc::lookupGlobalVar(const std::string& vn) {
  return withContext([&](auto&) { return this->globals->getOrCreateVarDecl(vn, *this->module()); });
}
#else
llvm::GlobalVariable* jitcc::maybeRefGlobal(const std::string& vn) {
  auto gv = this->globals.find(vn);
  if (gv != this->globals.end() && !is<Func>(gv->second.type)) {
    return refGlobal(gv->second.ref.var->getName().str(), gv->second.ref.var);
  }
  return 0;
}
#endif

#if LLVM_VERSION_MAJOR < 11
llvm::GlobalVariable* jitcc::refGlobal(const std::string& vn, llvm::GlobalVariable* gv) {
  llvm::Module* mod = module();

  if (!gv) {
    return 0;
  } else if (gv->getParent() == mod) {
    return gv;
  } else if (llvm::GlobalVariable *rgv = mod->getGlobalVariable(vn)) {
    return rgv;
  } else {
    return prepgv(new llvm::GlobalVariable(
                    *mod,
                    gv->getType()->getElementType(),
                    gv->isConstant(),
                    llvm::GlobalVariable::ExternalLinkage,
                    0,
                    vn),
                  sizeof(void*));
  }
}
#endif

llvm::GlobalVariable* jitcc::lookupVarRef(const std::string& vn) {
  // if any local variables shadow this global, hide it
#if LLVM_VERSION_MAJOR >= 11
  if (this->vtenv->contains(vn)) {
    return nullptr;
  }
#else
  for (auto vbs : this->vtenv) {
    if (vbs.find(vn) != vbs.end()) {
      return 0;
    }
  }
#endif

  // now if we've got a global with this name, we can get a pointer to it
  compileUnfinishedGlobalCheck(vn);
#if LLVM_VERSION_MAJOR >= 11
  return lookupGlobalVar(vn);
#else
  return maybeRefGlobal(vn);
#endif
}

#if LLVM_VERSION_MAJOR >= 11
llvm::Value* jitcc::loadConstant(const std::string& vn) {
  // A name defined as another function is that function, declared as any use
  // of it by its own name is (with how its arguments are extended, for one
  // that is bound from C++).
  const std::string fn = withContext([&](auto&) { return this->constants->fnAliasTarget(vn); });
  if (!fn.empty()) {
    if (llvm::Function* f = lookupFunction(fn)) {
      return f;
    }
  }
  return withContext(
      [&](auto&) { return this->constants->loadConstant(vn, *this->module(), *builder()); });
}
#else
llvm::Value* jitcc::loadConstant(const std::string& vn) {
  auto cv = this->constants.find(vn);
  if (cv != this->constants.end()) {
    return withContext([&](auto&) -> llvm::Value* {
      if (is<Array>(cv->second.mtype)) {
        return builder()->CreateLoad(refGlobal(vn, cv->second.ref));
      } else if (llvm::Value* r = refGlobal(vn, cv->second.ref)) {
#if   LLVM_VERSION_MAJOR <= 10
        return hasPointerRep(cv->second.mtype) ? r : builder()->CreateLoad(r);
#elif LLVM_VERSION_MAJOR <= 12 
        return hasPointerRep(cv->second.mtype) ? r : builder()->CreateAlignedLoad(r->getType()->getPointerElementType(), r, llvm::MaybeAlign(8));
#endif
      } else {
        return cv->second.value;
      }
    });
  }
  return nullptr;
}
#endif

ExprPtr jitcc::globalDefinition(const std::string& vn) const {
  auto ge = this->globalExprs.find(vn);
  return ge == this->globalExprs.end() ? ExprPtr() : ge->second;
}

namespace {
// calls a function at the end of a scope, however it is left (the function
// can't let an exception out)
template <typename F>
struct AtExit {
  F f;
  explicit AtExit(F f) : f(std::move(f)) {}
  ~AtExit() { this->f(); }
  AtExit(const AtExit&) = delete;
  AtExit& operator=(const AtExit&) = delete;
};

// puts the thread's memory region back to the one given at the end of a scope,
// however it is left
struct RestoreRegion {
  size_t r;
  explicit RestoreRegion(size_t r) : r(r) {}
  ~RestoreRegion() {
    try {
      setThreadRegion(this->r);
    } catch (...) {
      setThreadRegion(0); // that one was removed meanwhile; the scratch region never is
    }
  }
  RestoreRegion(const RestoreRegion&) = delete;
  RestoreRegion& operator=(const RestoreRegion&) = delete;
};
}

void jitcc::defineGlobal(const std::string& vn, const ExprPtr& ue) {
  std::string vname = vn.empty() ? (".global" + freshName()) : vn;
  // (the JIT never gives a symbol up, so the storage is linked under a name of its
  // own, one that the next definition of 'vname' can't collide with if this one fails)
  std::string sname = ".global" + freshName();
  using Thunk = void (*)();
  MonoTypePtr uety = requireMonotype(this->tenv, ue);
  noteIndexChecks(vname);

  if (isUnit(uety)) {
    // no storage necessary for units
    Thunk f = reinterpret_cast<Thunk>(reifyMachineCodeForFn(uety, list<std::string>(), list<MonoTypePtr>(), ue));
    const AtExit cleanUp([&]() {
      releaseMachineCode(reinterpret_cast<void*>(f));
      resetMemoryPool();
    });
    f();
  } else if (llvm::Constant *c = toLLVMConstant(this, is<Fn>(stripAssumpHead(ue)) != nullptr ? vname : sname + "_const", ue)) {
    // make a global constant ...
#if LLVM_VERSION_MAJOR >= 11
    if (is<Func>(uety) != nullptr) {
      withContext(
          [&](auto &) { return this->constants->storeFnAddr(vname, c); });
    } else {
      withContext([&](auto &) {
        return this->constants->createGVDef(vname, *module(), c, uety);
      });
    }
#else
    Constant& cv = this->constants[vname];
    cv.value = c;
    cv.type  = toLLVM(uety);
    cv.mtype = uety;

    if (is<Func>(uety)) {
      // functions are loaded by name rather than by constant value
      cv.ref = 0;
    } else {
      // (a record can be written to, so it is not a constant: see ConstantList::createGVDef)
      cv.ref = new llvm::GlobalVariable(*module(), cv.type, !isLargeType(uety), llvm::GlobalVariable::ExternalLinkage, c, vname);
    }
#endif
  } else if (is<Func>(uety) != nullptr) {
    // a function's name stands for its code: there is no variable here that could be initialized
    throw annotated_error(*ue, "Failed to get reference to global variable: " + writtenVarName(vname));
  } else {
    // make some space for this global data ...
    // (cleared, since the initializer can read it, or hand its address out, before storing into it)
    void* data = memset(this->globalData.malloc(sizeOf(uety)), 0, sizeOf(uety));
    // (compiled code finds a large value through one cell that holds the address of
    //  its storage, and bindGlobal already adds that cell for a pointer-represented type)
    if (isLargeType(uety) && !hasPointerRep(uety)) {
      void** pdata = reinterpret_cast<void**>(this->globalData.malloc(sizeof(void*)));
      *pdata = data;
      bindGlobal(sname, uety, pdata);
    } else {
      bindGlobal(sname, uety, data);
    }

    // The name is visible while the initializer is compiled and while it runs:
    // to the initializer itself, and to whatever the host compiles when it is
    // called from there. Should the initializer not finish, the name is taken
    // back, and this flag tells the code that was compiled meanwhile (it can
    // outlive the initializer) that there is no value to be had.
    bool* live = new (this->globalData.malloc(sizeof(bool))) bool(true);
    bindGlobal(sname + "_live", primty("bool"), live);

    struct Rollback {
      jitcc*             c;
      const std::string& vname;
      ~Rollback() { c->abandonUnfinishedGlobal(vname); }
    } rollback{this, vname};
    this->unfinishedGlobals[vname] = UnfinishedGlobal(sname + "_live", live);
    withContext([&](auto&) { this->aliasGlobalDecl(vname, sname); });

    // compile an initializer function for this expression
    llvm::BasicBlock* ibb = withContext([this](auto&) { return this->builder()->GetInsertBlock(); });
    llvm::Function* initfn = allocFunction(sname + "_init", MonoTypes(), primty("unit"));
    if (initfn == nullptr) {
      throw annotated_error(*ue, "Failed to allocate initializer function for '" + vname + "'.");
    }
    try {
      withContext([&](llvm::LLVMContext& c) {
        llvm::BasicBlock* bb = llvm::BasicBlock::Create(c, "entry", initfn);
        this->builder()->SetInsertPoint(bb);

        compile(assign(var(sname, uety, ue->la()), ue, ue->la()));
        this->builder()->CreateRetVoid();
        restoreInsertPoint(ibb);
      });
    } catch (...) {
      // don't leave the half-built initializer in the live module
      withContext([&](auto&) {
        restoreInsertPoint(ibb);
        this->forgetGlobalDecl(initfn->getName().str());
        discardFunction(initfn);
      });
      throw;
    }

    // compile and run this function, it should then perform the global variable assignment
    // (make sure that any allocation happens in the global context iff we need it: whenever the
    //  value is passed by address, which covers closures and more that hasPointerRep leaves out)
    auto f = reinterpret_cast<Thunk>(getMachineCode(initfn));

    const AtExit cleanUp([&]() {
      releaseMachineCode(reinterpret_cast<void*>(f));
#if LLVM_VERSION_MAJOR < 11
      initfn->eraseFromParent();
#endif
    });

    if (toLLVM(uety, /*asArg=*/true)->isPointerTy()) {
      const RestoreRegion was(pushGlobalRegion());
      f();
    } else {
      const AtExit release([]() { resetMemoryPool(); });
      f();
    }
    this->unfinishedGlobals.erase(vname);
  }

  this->globalExprs[vn] = ue;
}

void jitcc::abandonUnfinishedGlobal(const std::string& vn) {
  auto g = this->unfinishedGlobals.find(vn);
  if (g != this->unfinishedGlobals.end()) {
    *g->second.second = false;
    withContext([&](auto&) { this->forgetGlobalDecl(vn); });
    this->unfinishedGlobals.erase(g);
  }
}

void jitcc::compileUnfinishedGlobalCheck(const std::string& vn) {
  auto g = this->unfinishedGlobals.find(vn);
  if (g == this->unfinishedGlobals.end()) {
    return;
  }

  llvm::Function* f = lookupFunction(".failglobalref");
  if (f == nullptr) { throw std::runtime_error("Internal compiler error -- no global reference failure handler defined."); }

  withContext([&](llvm::LLVMContext& c) {
    llvm::Function*   thisFn    = builder()->GetInsertBlock()->getParent();
    llvm::BasicBlock* failBlock = llvm::BasicBlock::Create(c, "globalfailed", thisFn);
    llvm::BasicBlock* liveBlock = llvm::BasicBlock::Create(c, "globallive", thisFn);
    builder()->CreateCondBr(lookupVar(g->second.first, primty("bool")), liveBlock, failBlock);

    builder()->SetInsertPoint(failBlock);
    fncall(builder(), f, f->getFunctionType(), internConstString(writtenVarName(vn)));
    builder()->CreateUnreachable();

    builder()->SetInsertPoint(liveBlock);
  });
}

size_t jitcc::pushGlobalRegion() {
  std::string n = "global region @ " + str::from(reinterpret_cast<void*>(this));
  size_t grid = findThreadRegion(n);
  if (grid == static_cast<size_t>(-1)) {
    grid = addThreadRegion(n, &this->globalData);
  }
  return setThreadRegion(grid);
}

void* jitcc::memalloc(size_t sz, size_t asz) {
  const RestoreRegion was(pushGlobalRegion());
  return ::hobbes::memalloc(sz, asz);
}

// A local variable is a value of the function that bound it (an argument, or
// the result of an instruction), and means nothing in another function. A
// nested function is given the variables of the function around it through its
// closure, so it should never look one up. If one does, say so: the code
// generator would otherwise be handed a function that uses a value from
// outside of itself, which it crashes on.
static llvm::Value* localValue(const std::string& vn, llvm::Value* v, llvm::BasicBlock* at) {
  const llvm::Function* owner = nullptr;
  if (const auto* a = llvm::dyn_cast<llvm::Argument>(v)) {
    owner = a->getParent();
  } else if (const auto* i = llvm::dyn_cast<llvm::Instruction>(v)) {
    owner = i->getParent() != nullptr ? i->getParent()->getParent() : nullptr;
  } else {
    return v;
  }

  if (at != nullptr && owner != nullptr && at->getParent() != nullptr && owner != at->getParent()) {
    throw std::runtime_error("Internal compiler error, the local variable '" + writtenVarName(vn) + "' is used in a function that did not capture it");
  }
  return v;
}

llvm::Value* jitcc::lookupVar(const std::string& vn, const MonoTypePtr& vty) {
  // all units are the same
  if (isUnit(vty)) {
    return cvalue(true);
  }

  // try to find this variable up the local variable stack (unless we're ignoring local scope)
#if LLVM_VERSION_MAJOR >= 11
  if (!this->ignoreLocalScope) {
    if (auto* fn =
            withContext([&](auto&) { return this->vtenv->getOrCreateDecl(vn, *this->module()); })) {
      return withContext([&](auto&) { return localValue(vn, fn, this->builder()->GetInsertBlock()); });
    }
  }
#else
  if (!this->ignoreLocalScope) {
    for (size_t i = 0; i < this->vtenv.size(); ++i) {
      const VarBindings& vbs = this->vtenv[this->vtenv.size() - (i + 1)];
      auto vb = vbs.find(vn);
      if (vb != vbs.end()) {
        return localValue(vn, maybeRefGlobalV(vb->second), this->builder()->GetInsertBlock());
      }
    }
  }
#endif

  // try to find this variable as a global
#if LLVM_VERSION_MAJOR >= 11
  if (llvm::GlobalVariable* gv = lookupGlobalVar(vn)) {
#else
  if (llvm::GlobalVariable* gv = maybeRefGlobal(vn)) {
#endif
    compileUnfinishedGlobalCheck(vn);

#if LLVM_VERSION_MAJOR < 16
    return withContext([this, gv](auto&) { return loadValue(builder(), gv->getType()->getPointerElementType(), gv); });
#else
    return withContext([this, gv](auto&) { return loadValue(builder(), gv->getValueType(), gv); });
#endif
  }

  // maybe it's a function?
  if (llvm::Function* f = lookupFunction(vn)) {
    return f;
  }

  // try to find this variable as a constant
  if (llvm::Value* lc = loadConstant(vn)) {
    return lc;
  }

  // maybe it's an op?
  if (lookupOp(vn) != nullptr) {
    return compile(etaLift(vn, vty, LexicalAnnotation::null()));
  }

  // well there's no other way to find a variable ...
  throw std::runtime_error("Internal error, reference to undefined variable: " + writtenVarName(vn));
}

llvm::Value* jitcc::internConstString(const std::string& x) {
  auto v = this->internConstVars.find(x);
  if (v != this->internConstVars.end()) return lookupVar(v->second, arrayty(primty("char")));

  std::string vn = ".intern.str." + freshName();
  this->internConstVars[x] = vn;
  defineGlobal(vn, ExprPtr(mkarray(x, LexicalAnnotation::null())));
  return lookupVar(vn, arrayty(primty("char")));
}

#if LLVM_VERSION_MAJOR >= 11
void jitcc::pushScope() {
  this->vtenv->pushScope();
}

void jitcc::bindScope(const std::string& vn, llvm::Value* v) {
  this->vtenv->add(vn, v);
}

void jitcc::popScope() {
  this->vtenv->popScope();
}

size_t jitcc::scopeDepth() const {
  return this->vtenv->depth();
}

bool jitcc::boundInScope(const std::string& vn) const {
  return this->vtenv->containsInCurrentScope(vn);
}

void jitcc::unbindScope(const std::string& vn) {
  this->vtenv->removeFromCurrentScope(vn);
}

bool jitcc::hasGlobalDecl(const std::string& vn) const {
  return this->globals->contains(vn);
}

void jitcc::forgetGlobalDecl(const std::string& vn) {
  this->globals->remove(vn);
}

void jitcc::aliasGlobalDecl(const std::string& vn, const std::string& decl) {
  this->globals->alias(vn, decl);
}
#else
void jitcc::pushScope() {
  this->vtenv.push_back(VarBindings());
}

void jitcc::bindScope(const std::string& vn, llvm::Value* v) {
  this->vtenv.back()[vn] = v;
}

void jitcc::popScope() {
  if (this->vtenv.size() > 1) { // (see VTEnv::popScope, above)
    this->vtenv.pop_back();
  }
}

size_t jitcc::scopeDepth() const {
  return this->vtenv.size();
}

bool jitcc::boundInScope(const std::string& vn) const {
  return this->vtenv.back().find(vn) != this->vtenv.back().end();
}

void jitcc::unbindScope(const std::string& vn) {
  this->vtenv.back().erase(vn);
}

bool jitcc::hasGlobalDecl(const std::string& vn) const {
  return this->globals.find(vn) != this->globals.end();
}

void jitcc::forgetGlobalDecl(const std::string& vn) {
  this->globals.erase(vn);
}

void jitcc::aliasGlobalDecl(const std::string& vn, const std::string& decl) {
  this->globals[vn] = this->globals[decl];
}
#endif

llvm::Value* jitcc::compileAtGlobalScope(const ExprPtr& exp) {
  // An expression compiled this way comes out of a type (a file reference
  // carries the expression that yields its file), and the expression that a
  // type holds is the type's own copy, the same for everyone who writes that
  // expression (TExpr::make). It is not the node that was inferred with the
  // program being compiled, and any types on it were put there by a TypeOf
  // constraint, in whichever compiler asked first: code generated from them
  // would lay out the caller's data by somebody else's types. They are not
  // used here -- a copy is typed for the global scope that it is compiled in.
  ExprPtr gexp(exp->clone());
  try {
    Definitions ds;
    validateType(this->tenv, gexp, &ds);
  } catch (std::exception& ex) {
    // (not reported at the position of 'exp', which is wherever it was first written)
    throw std::runtime_error("Cannot type expression at global scope: " + show(exp) + " (" + ex.what() + ")");
  }

  // what every caller makes of the result is a file (the reader* that loads
  // and signals go through, or the writer* that allocations and stores do), so
  // nothing else is compiled for them. Whether the file is open for writing
  // is not looked at here.
  if (!isFileType(gexp->type()->monoType())) {
    throw std::runtime_error("Not a file at global scope: " + show(exp) + " :: " + showBounded(gexp->type()->monoType()));
  }

  // (put back as it was, not switched off: this may be reached while an outer
  // expression is being compiled at global scope)
  const bool ils = this->ignoreLocalScope;
  this->ignoreLocalScope = true;
  try {
    llvm::Value* r = compile(gexp);
    this->ignoreLocalScope = ils;
    return r;
  } catch (...) {
    this->ignoreLocalScope = ils;
    throw;
  }
}

#if LLVM_VERSION_MAJOR >= 11
llvm::Function* jitcc::lookupFunction(const std::string& fn) {
  return withContext(
      [&](auto&) { return this->globals->getOrCreateFuncDecl(fn, *this->module()); });
}
#else
llvm::Function* jitcc::lookupFunction(const std::string& fn) {
  llvm::Module* thisMod = module();

  for (size_t i = 0; i<this->modules.size(); ++i) {
    auto m = this->modules[i];
    if (llvm::Function* f = m->getFunction(fn)) {
      if (m == thisMod) {
        return f;
      } else {
        return externDecl(f, thisMod);
      }
    }
  }
  return 0;
}
#endif
llvm::Function* jitcc::compileFunction(const std::string& name, const str::seq& argns, const MonoTypes& argtys, const ExprPtr& exp) {
  UCFS fs;
  fs.push_back(UCF(name, argns, argtys, exp));
  unsafeCompileFunctions(&fs);
  return fs[0].result;
}

void jitcc::compileFunctions(const LetRec::Bindings& bs, std::vector<llvm::Function*>* result) {
  UCFS     fs;
  str::seq newExprs; // what this batch adds to 'globalExprs' (taken back out if it fails)
  try {
    for (const auto& b : bs) {
      if (this->globalExprs.find(b.first) == this->globalExprs.end()) { newExprs.push_back(b.first); }
      this->globalExprs[b.first] = b.second;
      noteIndexChecks(b.first);

      if (const Fn* f = is<Fn>(stripAssumpHead(b.second))) {
        if (const Func* fty = is<Func>(requireMonotype(this->tenv, b.second))) {
          fs.push_back(UCF(b.first, f->varNames(), fty->parameters(), f->body()));
        } else {
          throw std::runtime_error("Internal error, mutual recursion must be defined over mono-typed functions");
        }
      } else {
        throw std::runtime_error("Internal error, mutual recursion must be defined over functions");
      }
    }

    unsafeCompileFunctions(&fs);
  } catch (...) {
    for (const auto& vn : newExprs) { this->globalExprs.erase(vn); }
    throw;
  }

  if (result != nullptr) {
    for (const auto& f : fs) {
      result->push_back(f.result);
    }
  }
}

void jitcc::compileFunctions(const LetRec::Bindings& bs) {
  compileFunctions(bs, nullptr);
}

void jitcc::unsafeCompileFunctions(UCFS* ufs) {
  UCFS& fs = *ufs;

  // save our current write context to restore later
  llvm::BasicBlock* ibb = withContext([this](auto&) { return this->builder()->GetInsertBlock(); });

  // if anything below throws, back out of everything this call has done: a
  // half-built function left in the live module crashes the optimizer the next
  // time the module is finalized, and bindings to it would outlive it
  struct Rollback {
    jitcc*            c;
    UCFS&             fs;
    size_t            depth;
    llvm::BasicBlock* ibb;
    bool              armed = true;
    ~Rollback() { if (armed) { c->discardPartialFunctions(fs, depth, ibb); } }
  } rollback{this, fs, this->scopeDepth(), ibb};

  // prepare the environment for these mutually-recursive definitions
  for (auto &f : fs) {
    f.newScopeBinding = !this->boundInScope(f.name);
    f.newGlobalDecl   = f.name.empty() || !this->hasGlobalDecl(f.name);

    llvm::Function* fval = allocFunction(f.name.empty() ? ("/" + freshName()) : f.name, f.argtys, requireMonotype(this->tenv, f.exp));
    if (fval == nullptr) {
      throw std::runtime_error("Failed to allocate function");
    }

    if (f.newScopeBinding) { this->bindScope(f.name, fval); }
    f.result = fval;
  }

  // now compile each function
  for (const auto &f : fs) {
    llvm::Function*   fval = f.result;
    const UCF&        ucf  = f;
    MonoTypePtr       rty  = requireMonotype(this->tenv, ucf.exp);
    llvm::BasicBlock* bb = withContext(
        [fval](llvm::LLVMContext& c) { return llvm::BasicBlock::Create(c, "entry", fval); });

    withContext([this, bb](auto&) { return this->builder()->SetInsertPoint(bb); });

    // set argument names for safe referencing here
#if LLVM_VERSION_MAJOR >= 11
    this->pushScope();
#else
    this->vtenv.push_back(VarBindings());
#endif

    llvm::Function::arg_iterator a = fval->arg_begin();
    for (unsigned int i = 0; i < ucf.argns.size(); ++i) {
      if (isUnit(ucf.argtys[i])) {
#if LLVM_VERSION_MAJOR >= 11
        this->bindScope(ucf.argns[i], cvalue(true)); // this should never even be seen
#else
        this->vtenv.back()[ucf.argns[i]] = cvalue(true); // this should never even be seen
#endif
      } else {
        a->setName(ucf.argns[i]);

        llvm::Value* argv = &*a;
        if (is<FixedArray>(ucf.argtys[i]) != nullptr) {
          argv = withContext([&](auto&) {
            return cast(this->builder(), ptrType(toLLVM(ucf.argtys[i], false)), argv);
          });
        }
#if LLVM_VERSION_MAJOR >= 11
        this->bindScope(ucf.argns[i], argv);
#else
        this->vtenv.back()[ucf.argns[i]] = argv;
#endif
        ++a;
      }
    }

    withContext([&](auto&) {
      try {
        // compile the function body
        llvm::Value* cexp = compile(ucf.exp);
        if (isUnit(rty)) {
          this->builder()->CreateRetVoid();
        } else {
          this->builder()->CreateRet(cexp);
        }

#if LLVM_VERSION_MINOR == 3 or LLVM_VERSION_MINOR == 5
      this->fpm->run(*fval);
#endif

        // and we're done
        this->popScope();
        if (ibb != nullptr) { this->builder()->SetInsertPoint(ibb); }
      } catch (...) {
        if (ibb != nullptr) { this->builder()->SetInsertPoint(ibb); }
        this->popScope();
        throw;
      }
    });
  }

  rollback.armed = false;
}

void jitcc::abandonInterruptedWork() {
  // the scopes of the functions that were being compiled hold their arguments,
  // and a name is looked for there before it is looked for among the globals:
  // left open, a later expression that used one of those names would have been
  // compiled to read an argument of a function that it is not in
  while (this->scopeDepth() > 1) {
    this->popScope();
  }

  // (an expression that was being compiled at global scope had switched the
  // local scopes off, for every expression after it)
  this->ignoreLocalScope = false;

  // no initializer that was under way is going to finish: those globals have no value
  while (!this->unfinishedGlobals.empty()) {
    abandonUnfinishedGlobal(std::string(this->unfinishedGlobals.begin()->first));
  }

  // the builder was writing into the function that was being generated. The
  // block that it was to go back to was known to the abandoned frame alone, but
  // between compilations it is always the one made with the builder, that
  // belongs to no function: so another of those
  withContext([this](llvm::LLVMContext& c) {
    this->builder()->SetInsertPoint(llvm::BasicBlock::Create(c, "dummy"));
  });
}

void jitcc::restoreInsertPoint(llvm::BasicBlock* ibb) {
  if (ibb != nullptr) {
    this->builder()->SetInsertPoint(ibb);
  } else {
    this->builder()->ClearInsertionPoint();
  }
}

// take a function whose body could not be completed out of the live module
void jitcc::discardFunction(llvm::Function* f) {
  f->deleteBody();
  if (f->use_empty()) {
    f->eraseFromParent();
  } else {
    // something emitted alongside it still refers to it (and is dead code itself
    // now), so keep the module valid with a trapping body and free up the name
    withContext([&](llvm::LLVMContext& c) {
      llvm::IRBuilder<>(llvm::BasicBlock::Create(c, "discarded", f)).CreateUnreachable();
      f->setName(f->getName() + ".discarded");
    });
  }
}

void jitcc::discardPartialFunctions(UCFS& fs, size_t scopeDepth, llvm::BasicBlock* ibb) {
  withContext([&](auto&) {
    // back out to the caller's write context and scope (a throw between pushScope
    // and the body compile leaves the argument scope open)
    restoreInsertPoint(ibb);
    while (this->scopeDepth() > scopeDepth) { this->popScope(); }

    // forget the names and drop the bodies (they may refer to each other) before
    // removing the functions themselves
    for (auto& f : fs) {
      if (f.newScopeBinding) { this->unbindScope(f.name); }
      if (f.result != nullptr) {
        if (f.newGlobalDecl) { this->forgetGlobalDecl(f.result->getName().str()); }
        f.result->deleteBody();
      }
    }
    for (auto& f : fs) {
      if (f.result != nullptr) {
        discardFunction(f.result);
        f.result = nullptr;
      }
    }
  });
}

llvm::Value* jitcc::compileAllocStmt(llvm::Value* sz, llvm::Value* asz, llvm::Type* mty, bool zeroMem) {
  llvm::Function* f = lookupFunction(zeroMem ? "mallocz" : "malloc");
  if (f == nullptr) throw std::runtime_error("Expected heap allocation function as call.");
  return withContext([&](auto&) {
    return builder()->CreateBitCast(fncall(builder(), f, f->getFunctionType(), list(sz, asz)), mty);
  });
}

llvm::Value* jitcc::compileAllocStmt(size_t sz, size_t asz, llvm::Type* mty, bool zeroMem) {
  return compileAllocStmt(cvalue(static_cast<long>(sz)), cvalue(static_cast<long>(asz)), mty, zeroMem);
}

void jitcc::releaseMachineCode(void*) {
}

#if LLVM_VERSION_MAJOR >= 11
llvm::Function* jitcc::allocFunction(const std::string& fname, const MonoTypes& argl, const MonoTypePtr& rty) {
  const auto f = [=](llvm::Module& m) {
    llvm::Type* retType = toLLVM(rty, true);
    auto* f = llvm::Function::Create(
        llvm::FunctionType::get(retType, toLLVM(argl, true), false),
        fname.find(".patfs.") == 0 ? llvm::Function::InternalLinkage
                                   : llvm::Function::ExternalLinkage,
        fname, m);
    // Sub-32-bit return types need sign/zero extension attributes so the
    // callee extends the value in the return register per the platform ABI.
    // Without this, the upper bits may contain garbage on ARM64.
    // See also: https://bugs.llvm.org/show_bug.cgi?id=51163 (bool case)
    // (decided by the hobbes type: char and byte are the same LLVM type)
    extendReturnValue(f, rty);
    return f;
  };
  llvm::Function* ret = withContext([&](auto&) { return f(*this->module()); });

  if (fname.find(".rfn.t") != std::string::npos) {
    this->vtenv->add(fname, f);
  } else if (!this->globals->contains(fname)) {
    withContext([&](auto &) {
      return this->globals->add(
          fname, llvm::FunctionType::get(toLLVM(rty, true), toLLVM(argl, true),
                                         false));
    });
  }
  return ret;
}
#else
llvm::Function* jitcc::allocFunction(const std::string& fname, const MonoTypes& argl, const MonoTypePtr& rty) {
  llvm::Function* f =
    llvm::Function::Create(
      llvm::FunctionType::get(toLLVM(rty, true), toLLVM(argl, true), false),
      llvm::Function::ExternalLinkage,
      fname,
      module()
    );
  extendReturnValue(f, rty);
  return f;
}
#endif

void* jitcc::reifyMachineCodeForFn(const MonoTypePtr&, const str::seq& names, const MonoTypes& tys, const ExprPtr& exp) {
  return getMachineCode(compileFunction("", names, tys, exp));
}

// compilation shorthand
Values compile(jitcc* c, const Exprs& es) {
  Values r;
  for (const auto &e : es) {
    r.push_back(c->compile(e));
  }
  return r;
}

Values compileArgs(jitcc* c, const Exprs& es) {
  Values r;
  for (const auto& e : es) {
    MonoTypePtr  et = requireMonotype(c->typeEnv(), e);
    llvm::Value* ev = c->compile(e);

    if (const Prim* pt = is<Prim>(et)) {
      if (pt->representation()) {
        et = pt->representation();
      }
    }

    if (is<Array>(et) != nullptr) {
      // variable-length arrays need to be cast to a single type to pass LLVM's check
      r.push_back(withContext([&](auto&) {
          return c->builder()->CreateBitCast(ev, toLLVM(et));
      }));
    } else if (isUnit(et)) {
      // no need to pass unit anywhere
    } else {
      r.push_back(ev);
    }
  }
  return r;
}

ExprPtr jitcc::inlineGlobals(const ExprPtr& e) {
  ExprPtr s = e;
  while (true) {
    bool f = false;
    s = substitute(this->globalExprs, s, &f);
    if (!f) break;
  }
  return s;
}

op::~op() = default;


// One unsigned comparison refuses a negative index and one past the end. It
// is made in the code that indexes and not in a function that is called, so
// that LLVM can drop it where it can show the index is in range (as it does
// for a constant index of a fixed-length array, whose length is a constant).
// An index that is refused raises an error (funcdefs.C, failArrayIndex).
void jitcc::checkIndex(const LexicalAnnotation& la, llvm::Value* i, llvm::Value* len) {
  if (!this->checkArrayBounds()) {
    return;
  }

  llvm::Function* f = lookupFunction(".failArrayIndex");
  if (f == nullptr) { throw std::runtime_error("Internal compiler error -- no array index failure handler defined."); }

  withContext([&](llvm::LLVMContext& ctx) {
    llvm::Function* thisFn = builder()->GetInsertBlock()->getParent();

    llvm::BasicBlock* failBlock = llvm::BasicBlock::Create(ctx, "badindex", thisFn);
    llvm::BasicBlock* okBlock   = llvm::BasicBlock::Create(ctx, "index", thisFn);
    builder()->CreateCondBr(builder()->CreateICmpULT(i, len), okBlock, failBlock);

    builder()->SetInsertPoint(failBlock);
    fncall(builder(), f, f->getFunctionType(), list<llvm::Value*>(
      internConstString(la.filename()),
      cvalue(static_cast<long>(la.p0.first)),
      i,
      len
    ));
    builder()->CreateUnreachable();

    builder()->SetInsertPoint(okBlock);
  });
}

// (a count that is refused raises an error too: funcdefs.C, failArrayCount)
void jitcc::checkCount(const LexicalAnnotation& la, llvm::Value* n, llvm::Value* len) {
  if (!this->checkArrayBounds()) {
    return;
  }

  llvm::Function* f = lookupFunction(".failArrayCount");
  if (f == nullptr) { throw std::runtime_error("Internal compiler error -- no array count failure handler defined."); }

  withContext([&](llvm::LLVMContext& ctx) {
    llvm::Function* thisFn = builder()->GetInsertBlock()->getParent();

    llvm::BasicBlock* failBlock = llvm::BasicBlock::Create(ctx, "badcount", thisFn);
    llvm::BasicBlock* okBlock   = llvm::BasicBlock::Create(ctx, "count", thisFn);
    builder()->CreateCondBr(builder()->CreateICmpULE(n, len), okBlock, failBlock);

    builder()->SetInsertPoint(failBlock);
    fncall(builder(), f, f->getFunctionType(), list<llvm::Value*>(
      internConstString(la.filename()),
      cvalue(static_cast<long>(la.p0.first)),
      n,
      len
    ));
    builder()->CreateUnreachable();

    builder()->SetInsertPoint(okBlock);
  });
}

// A division that is refused raises an error (funcdefs.C, failDivideByZero
// and failDivideOverflow). The processor has no result for either: on x86-64
// both stop the process with a signal, and to LLVM both are undefined, so
// code compiled without the comparison may do anything.
void jitcc::checkDivisor(const LexicalAnnotation& la, llvm::Value* a, llvm::Value* b, bool isSigned) {
  if (!this->checkArithmetic()) {
    return;
  }

  llvm::Function* fz = lookupFunction(".failDivideByZero");
  llvm::Function* fo = lookupFunction(".failDivideOverflow");
  if (fz == nullptr || fo == nullptr) { throw std::runtime_error("Internal compiler error -- no division failure handler defined."); }

  withContext([&](llvm::LLVMContext& ctx) {
    llvm::Function* thisFn = builder()->GetInsertBlock()->getParent();
    auto* ity = llvm::cast<llvm::IntegerType>(b->getType());

    llvm::BasicBlock* zeroBlock = llvm::BasicBlock::Create(ctx, "divzero", thisFn);
    llvm::BasicBlock* okBlock   = llvm::BasicBlock::Create(ctx, "divisor", thisFn);
    builder()->CreateCondBr(builder()->CreateICmpNE(b, llvm::ConstantInt::get(ity, 0)), okBlock, zeroBlock);

    builder()->SetInsertPoint(zeroBlock);
    fncall(builder(), fz, fz->getFunctionType(), list<llvm::Value*>(
      internConstString(la.filename()),
      cvalue(static_cast<long>(la.p0.first))
    ));
    builder()->CreateUnreachable();

    builder()->SetInsertPoint(okBlock);

    if (isSigned) {
      llvm::BasicBlock* overBlock = llvm::BasicBlock::Create(ctx, "divover", thisFn);
      llvm::BasicBlock* divBlock  = llvm::BasicBlock::Create(ctx, "dividend", thisFn);
      llvm::Value* least = llvm::ConstantInt::get(ity, llvm::APInt::getSignedMinValue(ity->getBitWidth()));
      llvm::Value* over  = builder()->CreateAnd(
        builder()->CreateICmpEQ(a, least),
        builder()->CreateICmpEQ(b, llvm::Constant::getAllOnesValue(ity))
      );
      builder()->CreateCondBr(over, overBlock, divBlock);

      builder()->SetInsertPoint(overBlock);
      fncall(builder(), fo, fo->getFunctionType(), list<llvm::Value*>(
        internConstString(la.filename()),
        cvalue(static_cast<long>(la.p0.first))
      ));
      builder()->CreateUnreachable();

      builder()->SetInsertPoint(divBlock);
    }
  });
}

// A shift that is refused raises an error (funcdefs.C, failShiftDistance).
// To LLVM a shift by the number of bits of the value or more is undefined,
// and a negative distance is such a number read as unsigned.
void jitcc::checkShift(const LexicalAnnotation& la, llvm::Value* n, bool isSigned) {
  if (!this->checkArithmetic()) {
    return;
  }

  llvm::Function* f = lookupFunction(".failShiftDistance");
  if (f == nullptr) { throw std::runtime_error("Internal compiler error -- no shift failure handler defined."); }

  withContext([&](llvm::LLVMContext& ctx) {
    llvm::Function* thisFn = builder()->GetInsertBlock()->getParent();
    auto* ity = llvm::cast<llvm::IntegerType>(n->getType());
    const unsigned bits = ity->getBitWidth();

    llvm::BasicBlock* failBlock = llvm::BasicBlock::Create(ctx, "badshift", thisFn);
    llvm::BasicBlock* okBlock   = llvm::BasicBlock::Create(ctx, "shift", thisFn);
    builder()->CreateCondBr(builder()->CreateICmpULT(n, llvm::ConstantInt::get(ity, bits)), okBlock, failBlock);

    builder()->SetInsertPoint(failBlock);
    fncall(builder(), f, f->getFunctionType(), list<llvm::Value*>(
      internConstString(la.filename()),
      cvalue(static_cast<long>(la.p0.first)),
      builder()->CreateIntCast(n, longType(), isSigned),
      cvalue(static_cast<long>(bits))
    ));
    builder()->CreateUnreachable();

    builder()->SetInsertPoint(okBlock);
  });
}

} // namespace hobbes
