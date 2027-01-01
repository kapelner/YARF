#!/bin/sh
# scripts/link_engine.sh [--check]: links the files of bindings/engine and bindings/cpp into the R package, which R can only build from its own directory.
# Run it after adding, renaming or removing a file of the engine. --check changes nothing and fails if a link is missing or wrong.
set -eu
cd "$(dirname "$0")/.."
status=0
link() { # file, link, target as seen from the link
  if [ "$(readlink "$2" || true)" = "$3" ]; then return; fi
  if [ "$check" = 1 ]; then echo "$2 must be a link to $1: run scripts/link_engine.sh"; status=1; else ln -sfn "$3" "$2"; fi
}
check=0
if [ "${1:-}" = "--check" ]; then check=1; fi
for file in bindings/engine/src/*; do link "$file" "R/src/${file##*/}" "../../$file"; done
for file in bindings/cpp/*.cpp bindings/cpp/*.hpp; do link "$file" "R/src/${file##*/}" "../../$file"; done
for file in bindings/engine/include/*; do link "$file" "R/inst/include/${file##*/}" "../../../$file"; done
for file in R/src/* R/inst/include/*; do
  if [ -L "$file" ] && [ ! -e "$file" ]; then
    if [ "$check" = 1 ]; then echo "$file links to a file that is gone: run scripts/link_engine.sh"; status=1; else rm "$file"; fi
  fi
done
if [ "$check" = 1 ] && [ "$status" = 0 ]; then echo "link_engine: ok"; fi
exit $status
