#!/bin/sh
# Checks what the compiler does with its test expressions against the Lean
# model.
#
# usage: lean/difftest.sh <build directory>
#
# <build directory> is a CMake build of this repository. The script builds
# hobbes-lean-export there, has it write out every expression the tests pass
# to compileFn<T()> as the compiler types it, and has the model check each:
# the model's rules have to give the compiler's type, and the model's
# evaluation the compiled code's result. Expressions that use something the
# model does not cover are counted and skipped.
set -eu

if [ $# -ne 1 ]; then
  echo "usage: $0 <build directory>" >&2
  exit 2
fi
build=$(cd "$1" && pwd)
root=$(cd "$(dirname "$0")/.." && pwd)

out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT

cmake --build "$build" --target hobbes-lean-export --parallel "$(getconf _NPROCESSORS_ONLN)"
"$build/hobbes-lean-export" "$root"/test/*.C > "$out/tests.sexp"
"$build/hobbes-lean-export" "$root/lean/difftest/divergences.txt" > "$out/divergences.sexp"

cd "$root/lean"
lake build difftest

echo "== test expressions"
# the floor is below the number that agree today; raise it as the model grows
lake exe difftest "$out/tests.sexp" --min-agree 145

echo "== known divergences"
lake exe difftest "$out/divergences.sexp" --expect-differ
