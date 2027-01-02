
#ifndef HOBBES_EVAL_CC_HPP_INCLUDED
#define HOBBES_EVAL_CC_HPP_INCLUDED

#include <hobbes/eval/hlock.H>
#include <hobbes/eval/jitcc.H>
#include <hobbes/eval/search.H>
#include <hobbes/lang/expr.H>
#include <hobbes/lang/pat/regex.H>
#include <hobbes/lang/preds/subtype/obj.H>
#include <hobbes/lang/tylift.H>
#include <hobbes/lang/type.H>
#include <hobbes/lang/typeinf.H>
#include <hobbes/lang/typepreds.H>
#include <hobbes/lang/tyunqualify.H>
#include <hobbes/read/parser.H>

#include <hobbes/util/func.H>
#include <hobbes/util/region.H>
#include <hobbes/util/llvm.H>
#include <hobbes/util/str.H>

#include <iostream>
#include <map>
#include <memory>
#include <set>
#include <stdexcept>
#include <string>
#include <unordered_map>
#include <vector>

namespace hobbes {

// how a Connect constraint authenticates to a net REPL listener (hobbes/netauth.H)
namespace net { class NetREPLClientAuthenticator; }

// parameter parsing for the 'compileFn' family of functions
using ExprParser = std::function<ExprPtr (const std::string &)>;

template <typename... NamesAndExpr> struct PArgl {};
template <> struct PArgl<ExprPtr> {
  static str::seq names(const ExprPtr &) { return str::seq(); }
  static ExprPtr expr(const ExprParser &, const ExprPtr &e) { return e; }
};
template <> struct PArgl<std::string> {
  static str::seq names(const std::string &) { return str::seq(); }
  static ExprPtr expr(const ExprParser &p, const std::string &e) {
    return p(e);
  }
};
template <> struct PArgl<char *> {
  static str::seq names(char *) { return str::seq(); }
  static ExprPtr expr(const ExprParser &p, char *e) {
    return p(std::string(e));
  }
};
template <> struct PArgl<const char *> {
  static str::seq names(const char *) { return str::seq(); }
  static ExprPtr expr(const ExprParser &p, const char *e) {
    return p(std::string(e));
  }
};
template <typename... NamesAndExpr>
struct PArgl<const char *, NamesAndExpr...> {
  static str::seq names(const char *x, const NamesAndExpr &...args) {
    str::seq r = PArgl<NamesAndExpr...>::names(args...);
    r.insert(r.begin(), std::string(x));
    return r;
  }
  static ExprPtr expr(const ExprParser &p, const char *,
                      const NamesAndExpr &...args) {
    return PArgl<NamesAndExpr...>::expr(p, args...);
  }
};
template <typename... NamesAndExpr> struct PArgl<std::string, NamesAndExpr...> {
  static str::seq names(const std::string &x, const NamesAndExpr &...args) {
    str::seq r = PArgl<NamesAndExpr...>::names(args...);
    r.insert(r.begin(), x);
    return r;
  }
  static ExprPtr expr(const ExprParser &p, const std::string &,
                      const NamesAndExpr &...args) {
    return PArgl<NamesAndExpr...>::expr(p, args...);
  }
};

// the main compiler
class cc : public typedb {
private:
  // the types a compiler interns live in a process-wide memo that only
  // releases entries when compacted. Declared first so that it is destroyed
  // last: by then every other member has dropped its type references, and
  // the compaction releases whatever this compiler alone was keeping alive
  CompactMTypeMemoryAtExit compactTypesOnDestroy;

public:
  cc();
  virtual ~cc();

  // while it resolves constraints, the compiler writes definitions of its own,
  // one for each type class instance member that is used (".rfn.tN"). A
  // compiler made to keep them records each one as it types it, from the
  // prelude's on, for a tool that has to see all of the code an expression
  // runs. One made the usual way keeps none
  enum GeneratedDefinitions { DiscardGeneratedDefinitions, KeepGeneratedDefinitions };
  explicit cc(GeneratedDefinitions);

  // the generated definitions compiled so far, in the order they were
  // compiled, each with its typed expression (empty unless this compiler was
  // made to keep them)
  const LetRec::Bindings& generatedDefinitions() const;

  // the typed expression that a definition with a single type was compiled
  // from ('newBitvec', and not 'map', which is compiled once for each type it
  // is used at and is among the generated definitions), or null if this
  // compiler has no such definition by that name. For the same tools
  ExprPtr globalDefinition(const std::string& vname) const;

  // a function as 'compileFn' has just compiled it: the expression as it was
  // given, its body as typed and with its constraints resolved (what the code
  // was generated from), its arguments, and the code itself
  struct CompiledFunction {
    cc*         compiler;
    ExprPtr     source;
    ExprPtr     typed;
    str::seq    argNames;
    MonoTypes   argTypes;
    MonoTypePtr resultType;
    void*       code;
  };
  using CompiledFunctionObserver = std::function<void(const CompiledFunction&)>;

  // have every compiler in this process report each function it compiles
  // through 'compileFn', for a tool that has to see what a program compiles
  // as it runs (an empty observer stops the reports). A compiler made while
  // an observer is set keeps its generated definitions, as one made with
  // 'KeepGeneratedDefinitions' does, so that the observer can read them.
  // Returns the observer this one replaces, for a caller that means to put
  // it back
  static CompiledFunctionObserver observeCompiledFunctions(const CompiledFunctionObserver&);

  // parse expressions
  using readModuleFileFn = ModulePtr (*)(cc *, const std::string &);
  ModulePtr readModuleFile(const std::string &);
  void setReadModuleFileFn(readModuleFileFn);

  using readModuleFn = ModulePtr (*)(cc *, const std::string &);
  ModulePtr readModule(const std::string &);
  void setReadModuleFn(readModuleFn);

  using readExprDefnFn = std::pair<std::string, ExprPtr> (*)(cc *, const std::string &);
  std::pair<std::string, ExprPtr> readExprDefn(const std::string &);
  void setReadExprDefnFn(readExprDefnFn);

  using readExprFn = ExprPtr (*)(cc *, const std::string &);
  ExprPtr readExpr(const std::string &);
  MonoTypePtr readMonoType(const std::string &);
  void setReadExprFn(readExprFn);

  struct UnreachableMatches {
    LexicalAnnotation la;
    std::string lines;
  };
  using gatherUnreachableMatchesFn = void (*)(const UnreachableMatches &);
  void gatherUnreachableMatches(const UnreachableMatches &m);
  void setGatherUnreachableMatchesFn(gatherUnreachableMatchesFn f);

  // search for paths from one type to another
  // (currently just one-step paths, may be useful to consider multi-step paths)
  SearchEntries search(const MonoTypePtr &, const MonoTypePtr &);
  SearchEntries search(const ExprPtr &, const MonoTypePtr &);
  SearchEntries search(const std::string &, const MonoTypePtr &);
  SearchEntries search(const std::string &, const std::string &);

private:
  // parser functions
  readModuleFileFn readModuleFileF;
  readModuleFn readModuleF;
  readExprDefnFn readExprDefnF;
  readExprFn readExprF;

  gatherUnreachableMatchesFn gatherUnreachableMatchesF =
      [](const UnreachableMatches &) {};

public:
  // type-safe compilation to C++ function pointers
  template <typename RFn, typename... NamesAndExpr>
  typename func<RFn>::type compileFn(NamesAndExpr... args) {
    static_assert(
        func<RFn>::arity == sizeof...(NamesAndExpr) - 1,
        "Formal parameter list and expected function type arity mismatch");
    return rcast<typename func<RFn>::type>(unsafeCompileFn(
        lift<RFn>::type(*this), PArgl<NamesAndExpr...>::names(args...),
        PArgl<NamesAndExpr...>::expr(
            [&](const std::string &x) { return this->readExpr(x); }, args...)));
  }

  template <typename RFn, typename... NamesAndExpr>
  boolSafeFn<RFn> compileSafeFn(NamesAndExpr &&...args) {
    return {this->template compileFn<RFn>(std::forward<NamesAndExpr>(args)...)};
  }

  // perform type-checking, explicit type annotation, and type class resolution
  ExprPtr unsweetenExpression(const TEnvPtr &te, const ExprPtr &e);
  ExprPtr unsweetenExpression(const TEnvPtr &te, const std::string &vname,
                              const ExprPtr &e);
  ExprPtr unsweetenExpression(const ExprPtr &e);
  ExprPtr unsweetenExpression(const std::string &vname, const ExprPtr &e);
  ExprPtr normalize(const ExprPtr &e); // unalias + unsweeten

  // access the LLVM resources
  llvm::IRBuilder<> *builder() const;
  llvm::Module *module() const;

  // dump the contents of the active type environment (useful for debugging)
  void
  dumpTypeEnv(std::function<std::string const &(std::string const &)> const & =
                  [](std::string const &binding) -> std::string const & {
    return binding;
  }) const;
  void dumpTypeEnv(
      str::seq *syms, str::seq *types,
      std::function<std::string const &(std::string const &)> const & =
          [](std::string const &binding) -> std::string const & {
        return binding;
      }) const;
  std::string
  showTypeEnv(std::function<std::string const &(std::string const &)> const & =
                  [](std::string const &binding) -> std::string const & {
    return binding;
  }) const;

  const TEnvPtr &typeEnv() const;

  // forward-declare a variable binding
  void forwardDeclare(const std::string &vname, const QualTypePtr &qt);

  // is a variable merely forward-declared, or does it have a definition?
  bool hasValueBinding(const std::string &vname);

  // process and define a set of residual definitions produced by type
  // unqualification
  bool drainingDefs;
  LetRec::Bindings drainDefs;
  bool keepGeneratedDefs;
  LetRec::Bindings generatedDefs;
  str::seq drainTypeBindings; // names the current batch gave types to (undone if it fails)
  str::seq drainNames;        // names the current batch is to define (the instances that use them are withdrawn if it fails)
  void drainUnqualifyDefs(const Definitions &ds);
  void undoDrainedBatch(const str::seq &typed, const str::seq &names);
  // the same two lists for each batch that is being compiled just now (a
  // batch can be interrupted there too: see abandonInterruptedWork)
  std::vector<std::pair<str::seq, str::seq>> drainsCompiling;
  // A batch is compiled with indexes compared whatever checkArrayBounds was
  // given (see there). While one is, this is the setting to go back to: kept
  // here and not in a frame, for a batch that is interrupted (as above)
  bool drainForcesIndexChecks = false;
  bool drainIndexChecksWas    = true;

  // learn what there is to learn from some constraints (as 'refine' does, to a
  // fixed point), defining the functions of the instances generated for it --
  // also if this fails, since the type classes have those instances by then and
  // answer with them from then on
  void refineFully(const Constraints&, MonoTypeUnifier*);

  // let go of what the type classes remember about the types they have been
  // asked about, satisfied or not. They work out any of it again when asked,
  // so this changes no answer and costs the next few compiles some time. It is
  // for a compiler that lives long and has just been used on types it won't see
  // again -- the types of a request that was then refused, say: what the
  // classes remember holds those types in memory for the life of the compiler,
  // whatever is done to the type memo (compactMTypeMemory)
  void forgetResolutions();

  // For the thread that was compiling in this compiler when it left the
  // library by longjmp (see abandonThreadWork, in lang/threadwork.H). Call it
  // on that thread, with nothing of this compiler's running on it: it takes
  // the compiler's lock, which the abandoned frames may still hold, and only
  // the thread that held it can take it again -- any other thread waits for
  // good.
  //
  // Put back:
  //  * the batch of definitions that was being typed is dropped, as it is when
  //    typing it fails. Without this the compiler still takes itself to be in
  //    the middle of that batch, and every later definition is added to it
  //    and never compiled.
  //  * the scopes of local variables that the functions being generated had
  //    opened are closed, and looking names up in local scopes is switched
  //    back on. Without this a later expression that used the name of an
  //    argument of an abandoned function was compiled to read that argument.
  //  * instructions are written where nothing reads them again, and not into
  //    the function that was being generated.
  //  * a global that was in the middle of its initializer is left undefined,
  //    just as when the initializer throws: its name is free to be defined
  //    again, and code compiled meanwhile that refers to it throws when run.
  //
  // Not put back, because only the abandoned frames knew of it (an exception
  // thrown from the same place undoes all of this, from a list that is in the
  // frame that was abandoned):
  //  * each function that was being generated is still in the module that the
  //    next function is added to. If one has a block with no terminator,
  //    compiling that module fails or crashes in LLVM, and that is the module
  //    of whatever is compiled next.
  //  * the names of those functions are still bound to them: in the scope they
  //    were compiled in, which for a definition is the outermost one, that is
  //    never closed, and among the global declarations. So such a name counts
  //    as defined (hasValueBinding), can't be defined again, and an expression
  //    that uses it is compiled to call the function that was never finished.
  //  * the expressions of the definitions being compiled stay recorded for
  //    inlining, under those names.
  //  * names that the batch had already given types to, and that the abandoned
  //    frame alone knew of, keep their types; whether they have values is as
  //    above.
  // So this compiler is only known to be good afterwards if the thread was not
  // generating code when it left (not inside jitcc's compileFunctions or
  // defineGlobal), and nothing here can tell whether it was. After an
  // interrupt, the only way to be sure of a compiler is to make another.
  void abandonInterruptedWork();

  void unsweetenDefs(const Definitions &ds);

  // compile an expression and associate it with a name
  void define(const std::string &vname, const ExprPtr &e);
  void define(const std::string &vname, const std::string &expr);

  // shorthand for class instance definitions for classes with 0 or 1 members
  void overload(const std::string &, const MonoTypes &);
  void overload(const std::string &, const MonoTypes &, const ExprPtr &);
  void overload(const std::string &, const MonoTypes &, const std::string &);

  // add a type class instance to a known class (wrap up recursive
  // unsweetening/def-draining)
  void addInstance(const TClassPtr &, const TCInstancePtr &);

  // dump the contents of the generated module (useful for debugging)
  void dumpModule();

  // get the x86 machine code for an expression (useful for debugging)
  using bytes = std::vector<unsigned char>;
  bytes machineCodeForExpr(const std::string &expr);

  // type check an expression, lower it to LLVM IR and verify that IR, but
  // keep none of it and make no machine code for it (useful for testing the
  // compiler: returns the verifier's complaints, empty if the IR is
  // well-formed; an expression that fails to type check throws as usual)
  std::string verifyCodeForExpr(const ExprPtr &e);

  // the same, for an expression that is the body of a function of the named
  // arguments, as compileFn compiles one (the arguments are local variables
  // of the body, where every variable of an expression verified above is
  // bound inside it or is global). The type of the result is inferred.
  std::string verifyCodeForFn(const str::seq &names, const MonoTypes &argTys,
                              const ExprPtr &e);

  // keep track of C++ classes so that we can perform upcasts where necessary
  template <typename T> void addObj() {
    hlock _;
    this->objs->add<T>();
  }

  // convenience method for lifting C++ types
  template <typename T> PolyTypePtr liftType() {
    hlock _;
    return generalize(lift<T>::type(*this));
  }

  template <typename T> MonoTypePtr liftMonoType() {
    return lift<T>::type(*this);
  }

  // bind a C++ value (be sure it stays in scope!)
  void bind(const PolyTypePtr &tn, const std::string &vn, void *x);

  template <typename T> void bind(const std::string &vn, T *x) {
    hlock _;
    bind(generalize(liftValue<T *>::type(*this, x)), vn, rcast<void *>(x));
  }

  template <typename T, int N> void bindArr(const std::string &vn, T x[N]) {
    hlock _;
    bind(polytype(qualtype(arrayty(lift<T>::type(*this), N))), vn,
         rcast<void *>(x));
  }

  // simplify binding user functions
  template <typename R, typename... Args>
  void bind(const std::string &fn, R (*pfn)(Args...)) {
    hlock _;
    // (an 'unsigned short' is a hobbes 'short', so say which arguments are unsigned)
    bindExternFunction(fn, lift<R(Args...)>::type(*this), rcast<void *>(pfn),
                       std::vector<bool>{std::is_same<typename std::remove_cv<Args>::type, unsigned short>::value...});
  }

private:
  using TTyDef = std::pair<str::seq, MonoTypePtr>;
  using TTyDefs = std::unordered_map<std::string, TTyDef>;
  TTyDefs ttyDefs;

public:
  // allow the definition of transparent type aliases
  // ("transparent" in the sense that all other aspects of compilation see the
  // fully expanded type)
  void defineTypeAlias(const std::string &name, const str::seq &argNames,
                       const MonoTypePtr &ty) override;
  bool isTypeAliasName(const std::string &name) const override;
  MonoTypePtr replaceTypeAliases(const MonoTypePtr &ty) const override;

  // the number of type arguments a transparent alias takes (0 for an alias
  // without parameters, and for a name that is not an alias)
  size_t typeAliasArity(const std::string &name) const;

  // typedb interface
  PolyTypePtr opaquePtrPolyType(const std::type_info &ti, unsigned int sz,
                                bool inStruct) override;
  MonoTypePtr opaquePtrMonoType(const std::type_info &ti, unsigned int sz,
                                bool inStruct) override;

  PolyTypePtr generalize(const MonoTypePtr &mt) const override;

  MonoTypePtr defineNamedType(const std::string &name, const str::seq &argNames,
                              const MonoTypePtr &ty) override;
  bool isTypeName(const std::string &) const override;
  MonoTypePtr namedTypeRepresentation(const std::string &) const override;

  // an 'unsafe' compilation method
  //   (the compiled function will conform to the input type description, but
  //   this type structure will not be available to C++)
  void *unsafeCompileFn(const MonoTypePtr &retTy, const str::seq &names,
                        const MonoTypes &argTys, const ExprPtr &exp);
  void *unsafeCompileFn(const MonoTypePtr &fnTy, const str::seq &names,
                        const ExprPtr &exp);
  void *unsafeCompileFn(const MonoTypePtr &fnTy, const str::seq &names,
                        const std::string &exp);
  void releaseMachineCode(void *);

  // Resolving a (Process "cmd" p) type-class constraint spawns "cmd" as a
  // side effect of type-checking, not evaluation (STRFR-433927) -- disabled
  // by default. Call this to allow the exact command strings in
  // allowedCmds to be spawned; only meaningful for embedding applications
  // that both need (Process ...) sub-process I/O and only ever type-check
  // trusted source through this cc.
  void enableProcessSpawning(const std::set<std::string> &allowedCmds);

  // Resolving a (Connect "host:port" c) type-class constraint opens a
  // connection to a remote peer as a side effect of type-checking, not
  // evaluation -- disabled by default. Call this to allow the exact
  // "host:port" strings in allowedHostPorts to be connected to; only
  // meaningful for embedding applications that both need this
  // remote-connection feature and only ever type-check trusted source
  // through this cc. Matching is on the literal string written in the
  // constraint, and each call replaces any previous allowlist.
  void enableRemoteConnections(const std::set<std::string> &allowedHostPorts);
  // ... or every target, for a cc that only ever sees trusted source
  void enableRemoteConnections();

  // Use an authenticated netREPL handshake when Connect opens this exact
  // host:port. This configures credentials only; the target must still be
  // permitted with enableRemoteConnections.
  void setRemoteConnectionSharedSecret(const std::string &hostPort,
                                       const std::string &sharedSecret);
  // ... or any other handshake the listener at this exact host:port requires
  // (hobbes/netauth.H). The latest setting for a host:port replaces any
  // earlier one, shared secret or authenticator.
  void setRemoteConnectionAuthenticator(
      const std::string &hostPort,
      const std::shared_ptr<const net::NetREPLClientAuthenticator> &authenticator);

  // Resolving an (Invoke ...) type-class constraint ships code to a remote
  // peer and executes it there as a side effect of type-checking, not
  // evaluation -- disabled by default, independent of
  // enableRemoteConnections above (being willing to connect to a host does
  // not imply trusting it to run code). Call this to allow the exact
  // "host:port" strings in allowedHostPorts (as reported by
  // Client::remoteHost(), i.e. the literal string the connection was made
  // with) to be invoked on. Each call replaces any previous allowlist.
  void enableRemoteInvocation(const std::set<std::string> &allowedHostPorts);
  // ... or every target, for a cc that only ever sees trusted source
  void enableRemoteInvocation();

  // Resolving a (LoadFile "path" t) constraint for an outputFile-shaped t
  // creates/truncates a file at "path" as a side effect of type-checking,
  // not evaluation -- disabled by default. Call this to allow the exact
  // paths in allowedPaths to be opened for writing; only meaningful for
  // embedding applications that both need outputFile and only ever
  // type-check trusted source through this cc. Matching is on the literal
  // path written in the constraint, *before* str::expandPath -- allowlist
  // "$HOME/x.db" to permit source that spells it that way, not the
  // resolved path. Each call replaces any previous allowlist, and that
  // applies to paths this cc has already opened: a later call that drops a
  // path makes further constraint resolution for it fail, though it does
  // not close the file already created.
  void enableFileWrites(const std::set<std::string> &allowedPaths);
  // ... or every target, for a cc that only ever sees trusted source
  void enableFileWrites();

  // Resolving an (Ls "pattern" x) constraint globs the filesystem and puts
  // the matching names into the type as a side effect of type-checking, not
  // evaluation -- disabled by default, so that type-checking untrusted text
  // cannot enumerate the host's filesystem. Call this to allow the exact
  // patterns in allowedPatterns (matched as written in the constraint) ...
  void enableFilesystemGlobs(const std::set<std::string> &allowedPatterns);
  // ... or every pattern, for a cc that only ever sees trusted source
  void enableFilesystemGlobs();

  // Language options that apply to every module compiled through this cc, in
  // addition to whatever 'option' lines a module carries itself.
  //
  // A module's definitions are translated with the module's own options
  // (cmodule.C), and a module almost never declares 'option Safe' -- so
  // without this, an application that compiles expressions under Safe gets no
  // filtering at all on the modules it loads, nor on the modules those
  // import. Set this to the option set the application means to hold
  // everything it compiles to.
  void setModuleOptions(const std::vector<std::string> &opts);
  // by value: the caller may hold this across a compile, and another thread
  // may set it meanwhile
  std::vector<std::string> moduleOptions() const;

  // Whether a pair of a pointer and a length, (<char> * long) or
  // (long * <char>), is an array of that many characters. It is unless this
  // is set to false, and setModuleOptions sets it to false when the options
  // include Safe (and to true when they do not), as compiling a module does
  // for as long as that module is under Safe. The length of such a pair is
  // whatever the pair says: the pair that C++ hands over says the truth, but
  // a program can write a pair of its own, with any length, around a pointer
  // it has. A std::string_view is the same pointer and length in a type that
  // a program cannot make, and is an array whatever this says.
  void trustPointerLengthPairs(bool f);
  bool trustPointerLengthPairs() const;

  // Whether xs[i] and xs[i] <- v, for an array xs of type [a], and
  // saelem(xs, i) and saelem(xs, i) <- v, for one of type [:a|n:], compare i
  // with the length of xs before they read or write the element (and
  // saacopy the number of elements it copies with the length of each array). They do unless
  // this is set to false. An index outside the array then raises an error
  // (a std::runtime_error) in place of reading or writing memory that is not
  // the array's. Setting this changes the code compiled from then on, not
  // code that is already compiled; with it off, an index outside the array
  // is undefined behaviour, as it was before the check existed.
  //
  // The setting is for what is compiled through this compiler by name or as
  // an expression: the expressions and functions it is given to compile, and
  // the definitions of one type it is given. The functions the compiler
  // writes for itself, one for each type that a definition of many types or a
  // type class instance is used at, compare their indexes whatever this is
  // set to, as the boot scripts' functions of one type do (they are compiled
  // when the compiler is made). So what the boot scripts define compares its
  // indexes always, and a program that calls it, written under Safe or not,
  // has the same comparisons from it with either setting.
  void checkArrayBounds(bool f);
  bool checkArrayBounds() const;

  // whether the named definition was compiled while checkArrayBounds was off
  bool definedWithoutIndexChecks(const std::string& vname) const;

  // Whether an integer division or remainder compares its divisor with zero
  // (and, for a signed type, its dividend with the least number of the type
  // when the divisor is -1), and a shift its distance with the number of bits
  // of the value it shifts, before the operator is used. They do unless this
  // is set to false. A division by zero, a division of the least number by
  // -1, and a shift by a negative distance or by the number of bits or more
  // then raise an error (a std::runtime_error): none of them has a result,
  // and without the comparison each is undefined behaviour (on x86-64 the two
  // divisions stop the process with a signal). Setting this changes the code
  // compiled from then on, not code that is already compiled.
  void checkArithmetic(bool f);
  bool checkArithmetic() const;

  // compile/optimization options
  void buildInterpretedMatches(bool f);
  bool buildInterpretedMatches() const;
  void requireMatchReachability(bool f);
  bool requireMatchReachability() const;
  void ignoreUnreachableMatches(bool f);
  bool ignoreUnreachableMatches() const;
  void alwaysLowerPrimMatchTables(bool);
  bool alwaysLowerPrimMatchTables() const;
  void buildColumnwiseMatches(bool f);
  bool buildColumnwiseMatches() const;
  void regexMaxExprDFASize(size_t f);
  size_t regexMaxExprDFASize() const;
  void regexMaxExprDFATransitions(size_t f);
  size_t regexMaxExprDFATransitions() const;
  void regexMaxDFAStates(size_t f);
  size_t regexMaxDFAStates() const;
  void throwOnHugeRegexDFA(bool f);
  bool throwOnHugeRegexDFA() const;
  void regexDFAOverNFAMaxRatio(int f);
  int regexDFAOverNFAMaxRatio() const;

  // the largest `parse {}` grammar to generate a parser for, measured as the
  // sum over its LALR(1) states of each state's stack depth (see parse/parser.C)
  void parserMaxStackDepthSum(size_t f);
  size_t parserMaxStackDepthSum() const;

  // and measured as the number of items in its LR(0) states (see parse/parser.C)
  void parserMaxItems(size_t f);
  size_t parserMaxItems() const;

  // and measured as the number of steps taken to find its LALR(1) lookahead (see parse/parser.C)
  void parserMaxLookahead(size_t f);
  size_t parserMaxLookahead() const;

  // and measured as the nodes of the expression generated for it, which count the stack
  // values each entry of its table passes and the reduce expression each one holds
  //   (these last three bound the grammars of one read together; see parse/parser.C)
  void parserMaxExprSize(size_t f);
  size_t parserMaxExprSize() const;

  UnreachableMatchRowsPtr unreachableMatchRowsPtr;

  // allow low-level functions to be added
  void bindLLFunc(const std::string &, op *);

  // bind external functions
  void bindExternFunction(const std::string &fname, const MonoTypePtr &fty,
                          void *fn);
  void bindExternFunction(const std::string &fname, const MonoTypePtr &fty,
                          void *fn, const std::vector<bool> &unsignedShortArgs);

  // allocate global data
  void *memalloc(size_t, size_t);

  template <typename T> array<T> *makeArray(size_t n) {
    auto *r = reinterpret_cast<array<T> *>(
        this->memalloc(checkedArrayAllocSize(n, sizeof(T)),
                       std::max<size_t>(sizeof(long), alignof(T))));
    r->size = n;
    if (r->size > 0) {
      new (r->data) T[r->size];
    }
    return r;
  }

private:
  // cache for expression search results
  SearchCache searchCache;

  // optimization options
  bool genInterpretedMatch;
  std::vector<std::string> modOpts; // see setModuleOptions
  bool trustPtrLenPairs = true;     // see trustPointerLengthPairs
  bool checkMatchReachability;
  bool ignoreUnreachablePatternMatchRows = false;
  bool lowerPrimMatchTables;
  bool columnwiseMatches;
  // a regex's DFA is compiled one of two ways: under maxExprDFASize states
  // and maxExprDFATransitions transitions it is spelled out as an expression
  // (one switch case per state, one range test per transition) and typed and
  // compiled like any other code; past either bound it is handed to an
  // interpreter as a table. The expression form costs compile time in
  // proportion to its size, and both figures bound it since a DFA can be wide
  // (many transitions per state) as easily as it can be long. (Capture groups
  // make no difference: where they are is found apart from the DFA.)
  size_t maxExprDFASize = {1000};
  size_t maxExprDFATransitions = {10000};
  // a regex's DFA can be exponentially larger than the regex, so refuse to
  // build one past this many states rather than let a short regex literal
  // consume the machine
  size_t maxDFAStates = {10000};
  size_t maxParserStackDepthSum = {100000};
  size_t maxParserItems = {500000};
  size_t maxParserLookahead = {5000000};
  size_t maxParserExprSize = {4000000};
  // abort compilation of regexes which translate into huge dfa transition
  // states
  bool shouldThrowOnHugeRegexDFA = false;
  int dfaOverNfaMaxRatio = 4;

  // the regex matchers compiled into this compiler so far, by an encoding of
  // the regexes each one matches. A match on the same regexes reuses the
  // matcher already defined for them rather than defining another: every
  // regex literal read is determinized and compiled into a function here, and
  // nothing removes those, so this is what keeps a process that keeps reading
  // the same regexes -- the same expression text over RPC, say -- from
  // growing by a matcher per read (see makeRegexFn)
  friend CRegexes makeRegexFn(cc *, const Regexes &, const LexicalAnnotation &);
  std::unordered_map<std::string, CRegexes> regexFnCache;

  // the bound root type-def environment
  using TypeAliasMap = std::map<std::string, PolyTypePtr>;

  TEnvPtr tenv;
  TypeAliasMap typeAliases;

  PolyTypePtr lookupVarType(const std::string &vname) const;

  // global variables
  void definePolyValue(const std::string &vname, const ExprPtr &unsweetExp);

  // track C++ object relationships
  ObjsPtr objs;

  // the JIT engine that compiles our monotyped expressions
  jitcc *jit;

public:
  // compiler-local type structure caches for internal use
  // (keyed by the type itself, not its address: the key has to outlive its
  //  entry, or a later type allocated at the same address gets its result)
  std::unordered_map<MonoTypePtr, MonoTypePtr> unappTyDefns;

  cc(const cc &) = delete;
  void operator=(const cc &) = delete;
};

#define LIFTCTY(cc, e) (cc).liftMonoType<decltype(e)>()

template <typename T> struct rccF {
  [[noreturn]] static T compile(cc *, const str::seq &, const std::string &) {
    throw std::runtime_error(
        "Internal error, unsupported compilation target type");
  }
};

template <typename R, typename... Args> struct rccF<R (*)(Args...)> {
  using cbF = R (*)(Args...);
  static cbF compile(cc *c, const str::seq &vns, const std::string &expr) {
    return rcast<cbF>(c->unsafeCompileFn(lift<cbF>::type(*c), vns, expr));
  }
};

template <typename T>
T compileTo(cc *c, const str::seq &vns, const std::string &expr) {
  return rccF<T>::compile(c, vns, expr);
}

} // namespace hobbes

// support binding to C++ class member functions
#define memberfn(e) &hobbes::mfnThunk<decltype(e), decltype(e), e>::fn

#endif
