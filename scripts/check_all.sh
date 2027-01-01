#!/bin/sh
# scripts/check_all.sh: the checks that the engine has no R and that the vignette fits its master, the C++ tests and the R tests, at the same time.
# YARF_CPP_BUILD: the directory of the CMake build (default: a directory in TMPDIR that is used again)
set -eu
cd "$(dirname "$0")/.."
build="${YARF_CPP_BUILD:-${TMPDIR:-/tmp}/yarf-cpp-build}"
mkdir -p "$build"
python3 scripts/check_core_no_r.py
python3 scripts/check_r_is_thin.py
python3 scripts/vignette/vignette_source.py check
scripts/link_engine.sh --check
scripts/check_unity.sh
launcher=""
if command -v ccache > /dev/null; then launcher="-DCMAKE_CXX_COMPILER_LAUNCHER=ccache"; export CCACHE_DIR="${YARF_CCACHE_DIR:-${TMPDIR:-/tmp}/yarf-ccache}"; fi
(cmake -S cpp_tests -B "$build" $launcher && cmake --build "$build" -j 4 && ctest --test-dir "$build" --output-on-failure -j 4) > "$build/log" 2>&1 &
cpp=$!
status=0
scripts/test.sh || status=1
if wait $cpp; then grep 'tests passed' "$build/log"; else tail -40 "$build/log"; echo "RESULT cpp fail"; status=1; fi
exit $status
