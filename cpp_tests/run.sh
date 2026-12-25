#!/usr/bin/env bash
# Tests the C++ engine without R: compiles engine_test.cpp with it in a temporary directory and runs it.
# Environment: CXX (default g++), CXXFLAGS (say -fsanitize=thread), EIGEN (the folder with the Eigen headers; default: the R package RcppEigen)
set -euo pipefail
root="$(cd "$(dirname "$0")/.." && pwd)"
eigen="${EIGEN:-$(Rscript -e 'cat(system.file("include", package = "RcppEigen"))')}"

if grep -nE '#include *<(R|Rcpp|Rinternals|Rmath)' "$root"/YARF/src/yarf_*.cpp "$root"/YARF/src/yarf_*.h "$root"/YARF/inst/include/YARF.h; then
  echo "the engine must be free of R: it runs on worker threads" >&2
  exit 1
fi
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
# shellcheck disable=SC2086
"${CC:-gcc}" -std=c11 -O1 ${CXXFLAGS:-} -D_GNU_SOURCE -c "$root/YARF/src/quickjs.c" -o "$work/quickjs.o" -pthread
# shellcheck disable=SC2086
"${CXX:-g++}" -std=c++17 -O1 -g -Wall -Wextra ${CXXFLAGS:-} -I"$root/YARF/inst/include" -I"$root/YARF/src" -isystem "$eigen" \
  "$root/cpp_tests/engine_test.cpp" "$root"/YARF/src/yarf_*.cpp "$work/quickjs.o" -o "$work/engine_test" -pthread -ldl
# ThreadSanitizer cannot start with the address randomization of new kernels
if [[ "${CXXFLAGS:-}" == *thread* ]] && command -v setarch > /dev/null; then
  setarch -R "$work/engine_test"
else
  "$work/engine_test"
fi
