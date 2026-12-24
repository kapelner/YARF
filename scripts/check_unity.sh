#!/bin/sh
# scripts/check_unity.sh: the engine's files must also compile as one file, as a unity build does: no two may define the same name,
# even in unnamed namespaces. RCPP_EIGEN: the include directory of RcppEigen, asked of R by default.
set -eu
cd "$(dirname "$0")/../YARF/src"
eigen="${RCPP_EIGEN:-$(Rscript -e "cat(system.file('include', package = 'RcppEigen'))")}"
for file in yarf_*.cpp; do echo "#include \"$file\""; done | ${CXX:-g++} -std=c++17 -fsyntax-only -I. -I../inst/include -isystem "$eigen" -x c++ -
echo "check_unity: ok"
