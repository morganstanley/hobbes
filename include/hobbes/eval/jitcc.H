
#ifndef HOBBES_EVAL_JITCC_HPP_INCLUDED
#define HOBBES_EVAL_JITCC_HPP_INCLUDED

#include <hobbes/lang/expr.H>
#include <hobbes/lang/type.H>
#include <hobbes/util/region.H>

#include <hobbes/util/llvm.H>
#include <hobbes/eval/func.H>
#include <hobbes/eval/ctype.H>

#if LLVM_VERSION_MAJOR >= 11
#include <llvm/IR/ValueHandle.h>
#endif
#include <map>
#include <set>
#include <string>
#include <vector>

namespace llvm {
class GlobalVariable;
}

namespace hobbes {

// an operation, which can emit some specialized assembly code
class jitcc;
struct op {
  virtual ~op();

  // type : reports the functional type of this operator (may be polymorphic)
  virtual PolyTypePtr type(typedb&) const = 0;

  // apply : produces some assembly code out of a JIT compiler,
  //         assuming the given input/output types and with expressions provided for arguments
  virtual llvm::Value* apply(jitcc* ev, const MonoTypes& tys, const MonoTypePtr& rty, const Exprs& es) = 0;
};

#if LLVM_VERSION_MAJOR >= 11
class ORCJIT;
class Globals;
class VTEnv;
class ConstantList;
#endif

// a JIT compiler for monotyped expressions
class jitcc {
public:
  jitcc(const TEnvPtr&);
  ~jitcc();

  const TEnvPtr&     typeEnv() const;
  llvm::IRBuilder<>* builder() const;
  llvm::Module*      module();

  // get the address of a bound symbol
  void* getSymbolAddress(const std::string&);

#if LLVM_VERSION_MAJOR < 11
  // print all module contents
  void dump() const;
#endif

  // define a global from a primitive expression
  void defineGlobal(const std::string& vname, const ExprPtr& unsweetExp);

  // the typed expression a monotyped global was defined as (null if there is none by that name)
  ExprPtr globalDefinition(const std::string& vname) const;

  // define a global on some existing memory
  // (for a C++ function, 'unsignedShortArgs' says which of its arguments are
  //  'unsigned short', which the hobbes type 'short' does not tell from 'short')
  void bindGlobal(const std::string& vn, const MonoTypePtr& ty, void* x, const std::vector<bool>& unsignedShortArgs = std::vector<bool>());

  // is there a definition of the named symbol?
  bool isDefined(const std::string&) const;

  // compile a named or anonymous expression (into the current instruction stream)
  // these assume that expressions have explicit (mono-)type annotations
  llvm::Value* compile(const ExprPtr& exp);
  llvm::Value* compile(const std::string& vname, const ExprPtr& exp);

  // backtrack on local-scope to compile an expression that uses only global data
  // (the file of a file reference: a copy of the expression is typed in the global
  //  type environment, whatever is annotated on 'exp', and must be a file there)
  llvm::Value* compileAtGlobalScope(const ExprPtr& exp);

  // compile a function or a set of mutually-recursive functions
  llvm::Function* compileFunction(const std::string& name, const str::seq& argns, const MonoTypes& argtys, const ExprPtr& exp);
  void            compileFunctions(const LetRec::Bindings&, std::vector<llvm::Function*>* result);
  void            compileFunctions(const LetRec::Bindings&);

  // compile an allocation statement (to dynamically allocate some data)
  llvm::Value* compileAllocStmt(size_t sz, size_t asz, llvm::Type* mty, bool zeroMem = false);
  llvm::Value* compileAllocStmt(llvm::Value* sz, llvm::Value* asz, llvm::Type* mty, bool zeroMem = false);

  // begin a function with the given name, argument type list, return type
  llvm::Function* allocFunction(const std::string& fname, const MonoTypes& argl, const MonoTypePtr& rty);

  // bind within local scopes, and begin/end new nested local scopes
  void pushScope();
  void bindScope(const std::string& vn, llvm::Value* v);
  void popScope();
  size_t scopeDepth() const;

  // For the thread that was generating code here when it left by longjmp (see
  // cc::abandonInterruptedWork): back to the one scope that there is when
  // nothing is being compiled, to looking names up in it, and to writing
  // instructions where nothing reads them; a global that was in the middle of
  // its initializer loses its name again. What was being generated is not
  // undone -- see there. (Called while a compilation is live on this compiler
  // and carries on, it has closed that compilation's scopes under it: closing
  // them again is harmless, but what it compiles next is looked up without
  // them.)
  void abandonInterruptedWork();

  // whether code compiled from here on compares an array index with the
  // array's length before it uses it (see cc::checkArrayBounds)
  void checkArrayBounds(bool f) { this->arrayBoundsChecked = f; }
  bool checkArrayBounds() const { return this->arrayBoundsChecked; }

  // whether the named definition was compiled while indexes were not
  // compared (false for a name that is not a definition)
  bool definedWithoutIndexChecks(const std::string& vn) const { return this->uncomparedDefs.count(vn) != 0; }

  // write the comparison of the index 'i' with the length 'len' of what it
  // indexes, and the call that raises an error where it is outside (nothing is
  // written when indexes are not checked). 'la' is where the index is written.
  void checkIndex(const LexicalAnnotation& la, llvm::Value* i, llvm::Value* len);

  // the same for 'n', a number of elements to take from or put in something
  // of length 'len': it may be the whole length, where an index may not
  void checkCount(const LexicalAnnotation& la, llvm::Value* n, llvm::Value* len);

  // whether code compiled from here on compares the divisor of an integer
  // division or remainder, and the distance of a shift, with what the
  // operator is defined for before it uses it (see cc::checkArithmetic)
  void checkArithmetic(bool f) { this->arithmeticChecked = f; }
  bool checkArithmetic() const { return this->arithmeticChecked; }

  // write the comparison of the divisor 'b' with zero and, for a signed
  // division, of the dividend 'a' with the least number of its type when 'b'
  // is -1, ahead of the division or remainder of 'a' by 'b' (if divisions are
  // checked): the code that follows is reached only when the result is defined
  void checkDivisor(const LexicalAnnotation& la, llvm::Value* a, llvm::Value* b, bool isSigned);

  // write the comparison of the distance 'n' of a shift with the number of
  // bits of the value shifted (if shifts are checked): the code that follows
  // is reached only for a distance from 0 up to one less than that
  void checkShift(const LexicalAnnotation& la, llvm::Value* n, bool isSigned);

  bool   boundInScope(const std::string& vn) const; // in the innermost scope only
  void   unbindScope(const std::string& vn);        // from the innermost scope only

  // the registry of global declarations (a failed definition is taken back out of it)
  bool hasGlobalDecl(const std::string& vn) const;
  void forgetGlobalDecl(const std::string& vn);
  void aliasGlobalDecl(const std::string& vn, const std::string& decl); // 'vn' becomes a second name for the declaration 'decl'

  // produce some machine code from a function specification (input names, input types, expression body)
  void* reifyMachineCodeForFn(const MonoTypePtr& reqTy, const str::seq& names, const MonoTypes& tys, const ExprPtr& exp);
  void releaseMachineCode(void*);

  // bind a low-level function definition
  void bindInstruction(const std::string&, op*);

  // find a low-level function definition by name
  op* lookupOp(const std::string&) const;

  // lookup a variable, either in local scopes, globals, or constants
  llvm::Value* lookupVar(const std::string&, const MonoTypePtr&);

  // find a function by name (returns nullptr if not found)
  llvm::Function* lookupFunction(const std::string&);

  // maybe get a pointer to global data
  //   this will give a nullptr either if the variable is in local scope, or if there is no global variable with that name
  llvm::GlobalVariable* lookupVarRef(const std::string&);

  // produce a constant reference to an interned string
  llvm::Value* internConstString(const std::string&);

  // get the machine code produced for a given expression
  using bytes = std::vector<uint8_t>;
  bytes machineCodeForExpr(const ExprPtr&);

  // lower an expression to LLVM IR and run LLVM's verifier over it, without
  // producing machine code: everything the lowering added to the module is
  // taken back out again, so this is only good for testing the compiler
  // (returns the verifier's complaints, empty if the IR is well-formed)
  std::string verifyCodeForExpr(const ExprPtr&);

  // the same, for the body of a function of the named arguments
  std::string verifyCodeForFn(const str::seq& names, const MonoTypes& tys, const ExprPtr& exp);

  // inline all global definitions within an expression
  ExprPtr inlineGlobals(const ExprPtr&);

  // allocate some global data attached to this JIT
  void* memalloc(size_t, size_t);
private:
  TEnvPtr tenv;

  // produce some machine code for a compiled function
  void* getMachineCode(llvm::Function*, llvm::JITEventListener* listener = nullptr);

#if LLVM_VERSION_MAJOR >= 11
  std::unique_ptr<llvm::Module> currentModule;
#else
  // the current non-finalized module
  // (new definitions will be accumulated here)
  // (may be null, to lazily allocate modules)
  llvm::Module* currentModule = nullptr;
#endif

#if LLVM_VERSION_MAJOR < 11
  // the set of allocated modules
  typedef std::vector<llvm::Module*> Modules;
  Modules modules;
#endif

#if LLVM_VERSION_MAJOR >= 11

#else
#if LLVM_VERSION_MINOR == 6 || LLVM_VERSION_MINOR == 7 || LLVM_VERSION_MINOR == 8 || LLVM_VERSION_MAJOR == 4 || LLVM_VERSION_MAJOR <= 12
  // the set of allocated execution engines (each will own a finalized module from the set of modules)
  typedef std::vector<llvm::ExecutionEngine*> ExecutionEngines;
  ExecutionEngines eengines;
#elif LLVM_VERSION_MINOR == 3
  llvm::ExecutionEngine*     eengine;
  llvm::FunctionPassManager* fpm;
#elif LLVM_VERSION_MINOR == 5
  llvm::ExecutionEngine*             eengine;
  llvm::legacy::FunctionPassManager* fpm;
#else
#error "This version of LLVM is not supported"
#endif
#endif

  // support incremental construction of LLVM assembly sequences
  std::unique_ptr<llvm::IRBuilder<>> irbuilder;

  // the bound root function environment
  using FuncEnv = std::map<std::string, op *>;
  FuncEnv fenv;

  // keep track of variables and local scopes during compilation
#if LLVM_VERSION_MAJOR >= 11
  std::unique_ptr<VTEnv> vtenv;
#else
  typedef std::map<std::string, llvm::Value*> VarBindings;
  typedef std::vector<VarBindings>            VarBindingStack;
  VarBindingStack vtenv;
#endif
  bool ignoreLocalScope;
  bool arrayBoundsChecked = true;
  std::set<std::string> uncomparedDefs; // see definedWithoutIndexChecks
  void noteIndexChecks(const std::string& vn) {
    if (this->arrayBoundsChecked) { this->uncomparedDefs.erase(vn); } else { this->uncomparedDefs.insert(vn); }
  }
  bool arithmeticChecked = true;

  // compile sets of mutually-recursive functions (as a special case, single-function compilation)
  struct UCF {
    const std::string& name;
    const str::seq&    argns;
    MonoTypes          argtys;
    const ExprPtr&     exp;

    llvm::Function*    result;
    bool               newScopeBinding; // did compiling this bind 'name' in the current scope?
    bool               newGlobalDecl;   // did compiling this register 'name' as a global?

    inline UCF(const std::string& name, const str::seq& argns, const MonoTypes& argtys, const ExprPtr& exp)
      : name(name), argns(argns), argtys(argtys), exp(exp), result(nullptr), newScopeBinding(false), newGlobalDecl(false) { }
  };
  using UCFS = std::vector<UCF>;
  void unsafeCompileFunctions(UCFS*);

  // back out of functions whose compilation could not be completed
  void discardPartialFunctions(UCFS&, size_t scopeDepth, llvm::BasicBlock* ibb);
  void discardFunction(llvm::Function*);
  void restoreInsertPoint(llvm::BasicBlock*);

  // keep track of global variables
#if LLVM_VERSION_MAJOR >= 11
  std::unique_ptr<Globals> globals;
#else
  struct Global {
    MonoTypePtr           type;
    void*                 value;
    union {
      llvm::GlobalVariable* var;
      llvm::Function*       fn;
    } ref;
  };
  typedef std::map<std::string, Global> Globals;
  Globals globals;
#endif

  // keep track of global data (in case we need to dynamically allocate global variables of any type)
  region globalData;
  size_t pushGlobalRegion(); // (gives the region that was current, to be put back)

  // the globals whose initializers haven't finished yet, by name: for each, the symbol and the address of a flag
  // that is cleared if the initializer fails (code compiled in the meantime tests it at every reference to the global)
  using UnfinishedGlobal  = std::pair<std::string, bool*>;
  using UnfinishedGlobals = std::map<std::string, UnfinishedGlobal>;
  UnfinishedGlobals unfinishedGlobals;
  void abandonUnfinishedGlobal(const std::string&);
  void compileUnfinishedGlobalCheck(const std::string&);

  // keep track of global constants
#if LLVM_VERSION_MAJOR >= 11
  std::unique_ptr<ConstantList> constants;
#else
  struct Constant {
    llvm::Constant*       value;
    llvm::Type*           type;
    MonoTypePtr           mtype;
    llvm::GlobalVariable* ref;
  };
  typedef std::map<std::string, Constant> Constants;
  Constants constants;
#endif
  llvm::Value* loadConstant(const std::string&);

  // keep some interned strings, helpful for global constants and debug info
  using InternConstVars = std::unordered_map<std::string, std::string>;
  InternConstVars internConstVars;

#if LLVM_VERSION_MAJOR >= 11
  llvm::GlobalVariable* lookupGlobalVar(const std::string&);
#else
  // try to load a symbol as a global (may return nullptr if this can't be done)
  llvm::GlobalVariable* maybeRefGlobal(const std::string&);
  llvm::GlobalVariable* refGlobal(const std::string&, llvm::GlobalVariable*);
#endif

#if LLVM_VERSION_MAJOR < 11
  // pass through a value if it's not a global or if it's a global in the current module
  // else wrap it in an extern decl
  llvm::Value* maybeRefGlobalV(llvm::Value*);
#endif

  // keep track of monotyped definitions as expressions
  // (in case we want to inline them later)
  using GlobalExprs = std::map<std::string, ExprPtr>;
  GlobalExprs globalExprs;

#if LLVM_VERSION_MAJOR >= 11
  std::unique_ptr<ORCJIT> orcjit;
#endif
};

// shorthand for compilation over a sequence of expressions
using Values = std::vector<llvm::Value *>;

Values compile(jitcc*, const Exprs&);
Values compileArgs(jitcc*, const Exprs&);

}

#endif

