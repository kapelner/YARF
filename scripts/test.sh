#!/bin/sh
# scripts/test.sh [filter]: installs a copy of the package into a private, temporary library and runs its tests there, one
# process per test file, at most 4 at once. The filter is a regular expression for the names of the files, as in testthat.
# YARF_TEST_CORES changes the 4. ccache is used if there is one; YARF_CCACHE_DIR says where it keeps its files.
set -eu
root="$(cd "$(dirname "$0")/.." && pwd)"
filter="${1:-.}"
work="$(mktemp -d "${TMPDIR:-/tmp}/yarf-test.XXXXXX")"
trap 'rm -rf "$work"' EXIT INT TERM
mkdir "$work/lib"
tar -C "$root" --exclude='*.o' --exclude='*.so' --exclude='Makevars' --exclude='Makevars.win' --exclude='yarf_build_flags.h' \
  --exclude='YARF/docs' -cf - YARF | tar -C "$work" -xf -
if command -v ccache > /dev/null; then
  export CCACHE_DIR="${YARF_CCACHE_DIR:-${TMPDIR:-/tmp}/yarf-ccache}" CCACHE_NOHASHDIR=1 CCACHE_BASEDIR="$work"
  { cat "$HOME/.R/Makevars" 2> /dev/null || true; echo; echo 'CXX17 = ccache g++'; } > "$work/Makevars"
  export R_MAKEVARS_USER="$work/Makevars"
fi
if ! MAKEFLAGS=-j4 R CMD INSTALL --no-docs --no-test-load --library="$work/lib" "$work/YARF" > "$work/install.log" 2>&1; then
  grep -E 'error|Error' -A 6 "$work/install.log" | head -60
  echo "RESULT test fail: the package does not install"
  exit 1
fi
grep -E 'warning:' "$work/install.log" | sort -u | head -20 || true
export R_LIBS="$work/lib" NOT_CRAN="${NOT_CRAN:-true}" work
cd "$work/YARF/tests/testthat"
ls test-*.R | sed 's/^test-//; s/\.R$//' | grep -E -- "$filter" > "$work/files"
xargs -P "${YARF_TEST_CORES:-4}" -I{} sh -c 'Rscript -e "options(warn = 1); testthat::test_file(\"test-{}.R\", package = \"YARF\", load_package = \"installed\", reporter = \"check\", stop_on_failure = TRUE)" > "$work/{}.log" 2>&1 || echo {} >> "$work/failed"' < "$work/files"
for file in $(cat "$work/files"); do
  printf '%s: ' "$file"
  grep -E '^\[ FAIL' "$work/$file.log" | tail -1 || echo "no result"
done
if [ -s "$work/failed" ]; then
  for file in $(cat "$work/failed"); do echo "--- $file"; tail -60 "$work/$file.log"; done
  echo "RESULT test fail: $(tr '\n' ' ' < "$work/failed")"
  exit 1
fi
echo "RESULT test ok"
