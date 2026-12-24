#!/bin/sh
# scripts/check_unity.sh: the engine's files must also compile as one file, as a unity build does: no two may define the same name,
# even in unnamed namespaces. RCPP_EIGEN: the include directory of RcppEigen, asked of R by default.
set -eu
cd "$(dirname "$0")/../YARF/src"
eigen="${RCPP_EIGEN:-$(Rscript -e "cat(system.file('include', package = 'RcppEigen'))")}"
for file in yarf_*.cpp; do echo "#include \"$file\""; done | ${CXX:-g++} -std=c++17 -fsyntax-only -I. -I../inst/include -isystem "$eigen" -x c++ -
# the same for the files that use R, which a unity build also makes into one
flags="$(mktemp -d)"
trap 'rm -rf "$flags"' EXIT
for name in PORTABLE LTO PGO FLAGS UNITY; do echo "#define YARF_BUILD_$name \"\""; done > "$flags/yarf_build_flags.h"
r_include="$(Rscript -e "cat(paste0('-isystem ', c(R.home('include'), system.file('include', package = 'Rcpp'))))")"
for file in rcpp_*.cpp; do echo "#include \"$file\""; done | ${CXX:-g++} -std=c++17 -fsyntax-only -I. -I"$flags" -I../inst/include $r_include -isystem "$eigen" -x c++ -
echo "check_unity: ok"
