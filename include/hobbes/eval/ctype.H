
#ifndef HOBBES_EVAL_TYPE_HPP_INCLUDED
#define HOBBES_EVAL_TYPE_HPP_INCLUDED

#include <hobbes/lang/type.H>
#include <hobbes/util/llvm.H>
#include <vector>

namespace hobbes {

llvm::Type* llvmVarArrType(llvm::Type* elemty, int size = 1); // 'size' is a hint for array size but not necessarily meaningful

llvm::Type* toLLVM(const MonoTypePtr&, bool asArg = false);
Types toLLVM(const MonoTypes&, bool asArg = false);

// How a value narrower than a register is widened where it crosses a function
// boundary. C and C++ callers and callees expect this on some platforms (on Apple
// arm64 the callee widens what it returns and the caller widens what it passes,
// and each side relies on the other), and the LLVM type alone does not say which
// way to widen: char and byte are both i8.
enum class IntExtension { None, Sign, Zero };
IntExtension intExtension(const MonoTypePtr&);

// mark a function to widen the value it returns as its return type says
void extendReturnValue(llvm::Function*, const MonoTypePtr& rty);

// mark a call to widen the arguments it passes as their types say
// ('argtys' are the types of the arguments as written, unit arguments included)
void extendCallArguments(llvm::Value* call, const MonoTypes& argtys);

}

#endif
