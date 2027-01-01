#!/bin/sh
# scripts/test.sh [filter]: installs a copy of the package into a private, temporary library and runs its tests there, one
# process per test file, at most 4 at once. The filter is a regular expression for the names of the files, as in testthat.
# Remove that directory to compile everything again. YARF_TEST_CORES changes the 4. ccache is used if there is one; YARF_CCACHE_DIR says where it keeps its files.
set -eu
root="$(cd "$(dirname "$0")/.." && pwd)"
filter="${1:-.}"
work="$(mktemp -d "${TMPDIR:-/tmp}/yarf-test.XXXXXX")"
since="$(date +%s)"
trap 'rm -rf "$work"' EXIT INT TERM
mkdir "$work/lib"
# -h: the engine's files in R/ are links to bindings/engine
tar -C "$root" -h --exclude='*.o' --exclude='*.so' --exclude='Makevars' --exclude='Makevars.win' --exclude='yarf_build_flags.h' --exclude='unity_*.cpp' \
  --exclude='R/docs' -cf - R | tar -C "$work" -xf -
mv "$work/R" "$work/YARF"
if command -v ccache > /dev/null; then
  export CCACHE_DIR="${YARF_CCACHE_DIR:-${TMPDIR:-/tmp}/yarf-ccache}" CCACHE_NOHASHDIR=1 CCACHE_BASEDIR="$work"
  { cat "$HOME/.R/Makevars" 2> /dev/null || true; echo; echo 'CXX17 = ccache g++'; echo 'CC = ccache gcc'; } > "$work/Makevars"
  export R_MAKEVARS_USER="$work/Makevars"
fi
if ! MAKEFLAGS=-j4 R CMD INSTALL --no-docs --no-test-load --library="$work/lib" "$work/YARF" > "$work/install.log" 2>&1; then
  grep -E 'error|Error' -A 6 "$work/install.log" | head -60
  echo "RESULT test fail: the package does not install"
  exit 1
fi
grep -E 'warning:' "$work/install.log" | sort -u | head -20 || true
echo "installed after $(($(date +%s) - since)) s"
export R_LIBS="$work/lib" NOT_CRAN="${NOT_CRAN:-true}" work
cd "$work/YARF/tests/testthat"
# compiled custom functions are kept for each test file and version of YARF.h, on which alone their memory layout depends
custom="${YARF_CCACHE_DIR:-${TMPDIR:-/tmp}/yarf-ccache}/custom-$(cat "$work/YARF/inst/include/YARF.h" "$work/YARF/configure" | md5sum | cut -c1-12)"
export custom
ls test-*.R | sed 's/^test-//; s/\.R$//' | grep -E -- "$filter" > "$work/files"
xargs -P "${YARF_TEST_CORES:-4}" -I{} sh -c 'begin=$(date +%s); mkdir -p "$custom/{}"; Rscript -e "options(warn = 1, YARF.cache.dir = \"$custom/{}\"); testthat::test_file(\"test-{}.R\", package = \"YARF\", load_package = \"installed\", reporter = \"check\", stop_on_failure = TRUE)" > "$work/{}.log" 2>&1 || echo {} >> "$work/failed"; echo $(($(date +%s) - begin)) > "$work/{}.seconds"' < "$work/files"
for file in $(cat "$work/files"); do
  printf '%s (%s s): ' "$file" "$(cat "$work/$file.seconds")"
  result="$(grep -oE '\[ FAIL .*' "$work/$file.log" | tail -1)"  # can follow a message without a line break
  echo "${result:-no result}"
  [ -n "$result" ] || grep -qx "$file" "$work/failed" 2> /dev/null || echo "$file" >> "$work/failed"
done
if [ -s "$work/failed" ]; then
  for file in $(cat "$work/failed"); do echo "--- $file"; tail -60 "$work/$file.log"; done
  echo "RESULT test fail: $(tr '\n' ' ' < "$work/failed")"
  exit 1
fi
echo "RESULT test ok"
