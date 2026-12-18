#include <hobbes/eval/orcjitcc.H>

#include <llvm/Config/llvm-config.h>

#if LLVM_VERSION_MAJOR >= 11
#include <hobbes/hobbes.H>
#include <hobbes/util/llvm.H>

#include <llvm/ExecutionEngine/JITSymbol.h>
#include <llvm/ExecutionEngine/Orc/CompileUtils.h>
#include <llvm/ExecutionEngine/Orc/Core.h>
#include <llvm/ExecutionEngine/Orc/LLJIT.h>
#include <llvm/Support/AllocatorBase.h>
#include <llvm/Support/Compiler.h>
#include <llvm/Support/Error.h>
#if LLVM_VERSION_MAJOR >= 16
#include <llvm/TargetParser/Host.h>
#else
#include <llvm/Support/Host.h>
#endif
#include <llvm/Support/Process.h>
#if LLVM_VERSION_MAJOR >= 18
#include <llvm/Passes/PassBuilder.h>
#include <llvm/Transforms/Scalar/Reassociate.h>
#include <llvm/Transforms/Scalar/NewGVN.h>
#include <llvm/Transforms/Scalar/SimplifyCFG.h>
#include <llvm/Transforms/Scalar/TailRecursionElimination.h>
#endif

namespace {
llvm::Expected<llvm::orc::ThreadSafeModule>
optimizeModule(llvm::orc::ThreadSafeModule tsm,
               const llvm::orc::MaterializationResponsibility &) {
  tsm.withModuleDo([](llvm::Module &m) {
#if LLVM_VERSION_MAJOR >= 18
    llvm::PassBuilder PB;
    llvm::LoopAnalysisManager LAM;
    llvm::FunctionAnalysisManager FAM;
    llvm::CGSCCAnalysisManager CGAM;
    llvm::ModuleAnalysisManager MAM;
    PB.registerModuleAnalyses(MAM);
    PB.registerCGSCCAnalyses(CGAM);
    PB.registerFunctionAnalyses(FAM);
    PB.registerLoopAnalyses(LAM);
    PB.crossRegisterProxies(LAM, FAM, CGAM, MAM);
    llvm::FunctionPassManager FPM;
    FPM.addPass(llvm::ReassociatePass());
    FPM.addPass(llvm::NewGVNPass());
    FPM.addPass(llvm::SimplifyCFGPass());
    FPM.addPass(llvm::TailCallElimPass());
    llvm::ModulePassManager MPM;
    MPM.addPass(llvm::createModuleToFunctionPassAdaptor(std::move(FPM)));
    MPM.run(m, MAM);
#else
    auto fpm = llvm::legacy::FunctionPassManager(&m);
    fpm.add(llvm::createReassociatePass());
    fpm.add(llvm::createNewGVNPass());
    fpm.add(llvm::createCFGSimplificationPass());
    fpm.add(llvm::createTailCallEliminationPass());
    fpm.doInitialization();
    for (auto &f : m) {
      fpm.run(f);
    }
#endif

    hobbes::maybeInlineFunctionsIn(m);
  });

  return tsm;
}
} // namespace

namespace hobbes {

ORCJIT::ORCJIT() {
  // this is for testing
  // by default, no threading is enabled
  const auto tn = [] {
    const auto clamp = [](int v, int lo, int hi) -> int {
      return v < lo ? lo : (hi < v ? hi : v);
    };
    if (const auto n = llvm::sys::Process::GetEnv("HOBBES_COMPILE_THREADS")) {
      const int i = std::atoi(n->c_str());
      return static_cast<unsigned int>(
          clamp(i, 0, static_cast<int>(std::thread::hardware_concurrency())));
    }
    return 0U;
  }();

  // LLJIT, which compiles a module when one of its symbols is first looked up,
  // and not LLLazyJIT, which leaves each function to be compiled when it is
  // first called. hobbes looks a function up with the compiler lock held (see
  // eval/hlock.H) but its caller makes that first call without it, so a lazy JIT
  // took the function out of its module there (to compile it) with only the
  // lock of the LLVM context that every compiler shares -- while other threads,
  // holding the compiler lock, changed that context without the context's lock
  // (binding a value in a scope, destroying a compiler). Two threads then wrote
  // to the context's tables at once, and one of them crashed. Compiled here, a
  // function is whole by the time it is handed out, and calling it compiles
  // nothing.
  //
  // (LLVM 18 and later were given LLJIT first, for another reason: the lazy
  // JIT takes a module through bitcode and back, which had issues with opaque
  // pointers.)
  llvm::orc::LLJITBuilder jitBuilder;
  jit = llvm::cantFail(
      jitBuilder
          .setJITTargetMachineBuilder(
              llvm::cantFail(llvm::orc::JITTargetMachineBuilder::detectHost()))
          .setNumCompileThreads(tn)
          .create());
  jit->getIRTransformLayer().setTransform(optimizeModule);
  jit->getMainJITDylib().addGenerator(
      cantFail(llvm::orc::DynamicLibrarySearchGenerator::GetForCurrentProcess(
          jit->getDataLayout().getGlobalPrefix())));

  mangle = std::make_unique<llvm::orc::MangleAndInterner>(
      jit->getExecutionSession(), jit->getDataLayout());
}

ORCJIT::~ORCJIT() = default;

llvm::Error ORCJIT::addModule(std::unique_ptr<llvm::Module> m) {
  return withContext([&, this](auto &) {
    return jit->addIRModule(
        llvm::orc::ThreadSafeModule(std::move(m), threadSafeContext()));
  });
}

#if LLVM_VERSION_MAJOR < 16
llvm::Expected<llvm::JITEvaluatedSymbol> ORCJIT::lookup(llvm::StringRef name) {
#else
llvm::Expected<llvm::orc::ExecutorAddr> ORCJIT::lookup(llvm::StringRef name) {
#endif
  return jit->lookup(name);
}

llvm::Error ORCJIT::addExternalCallableSymbol(llvm::StringRef name, void *ptr) {
#if LLVM_VERSION_MAJOR >= 18
  return jit->getMainJITDylib().define(llvm::orc::absoluteSymbols(
      {{(*mangle)(name), {llvm::orc::ExecutorAddr::fromPtr(ptr),
                          llvm::JITSymbolFlags::Exported |
                              llvm::JITSymbolFlags::Callable}}}));
#else
  return jit->getMainJITDylib().define(llvm::orc::absoluteSymbols(
      {{(*mangle)(name), llvm::JITEvaluatedSymbol::fromPointer(
                             ptr, llvm::JITSymbolFlags::Exported |
                                      llvm::JITSymbolFlags::Callable)}}));
#endif
}

llvm::Error ORCJIT::addExternalNonCallableSymbol(llvm::StringRef name,
                                                 void *ptr) {
#if LLVM_VERSION_MAJOR >= 18
  return jit->getMainJITDylib().define(llvm::orc::absoluteSymbols(
      {{(*mangle)(name), {llvm::orc::ExecutorAddr::fromPtr(ptr),
                          llvm::JITSymbolFlags::Exported}}}));
#else
  return jit->getMainJITDylib().define(llvm::orc::absoluteSymbols(
      {{(*mangle)(name), llvm::JITEvaluatedSymbol::fromPointer(ptr)}}));
#endif
}
} // namespace hobbes
#endif
