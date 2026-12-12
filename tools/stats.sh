#!/usr/bin/env bash
# Repo statistics: line counts (cloc) and unit-test coverage (HPC).
# Run at the end of each unit and before a commit: tools/stats.sh (from any folder).
# Needs cloc (apt), cabal and hpc (ghcup).
set -euo pipefail

export PATH="$HOME/.ghcup/bin:$PATH"
cd "$(dirname "$0")/.."    # the repo root

echo "== Lines (cloc) =="
# cloc counts source code only: it skips .cabal, LICENSE, NOTICE and the golden case files,
# and would misread cabal.project as XML, so that one is excluded
cloc --quiet --exclude-dir=dist-newstyle --not-match-f='^cabal\.project$' .

echo "== Unit tests with coverage (HPC) =="
# -Werror: a warning fails the run (-v0 would hide it; coverage build only);
# hspec prints only failed tests and the summary line.
# -v0 does not silence HPC's "Writing: <file>.html" lines: drop them
# (|| true: grep exits 1 when it prints nothing, which set -o pipefail would treat as a failure)
cabal -v0 test stoatc-test --enable-coverage --ghc-options=-Werror \
  --test-show-details=direct --test-options=--format=failed-examples \
  | { grep -v '^Writing: ' || true; }

# HPC data: the .tix file (counts from the test run) and the .mix folder
# (the library's source map); found by name, so GHC and stoatc versions don't matter.
tix="$(find dist-newstyle -path '*/hpc/vanilla/tix/stoatc-test.tix')"
mix="$(find dist-newstyle -path '*/build/extra-compilation-artifacts/hpc/vanilla/mix' -not -path '*/t/*')"
package="$(ls "$mix")"     # e.g. stoatc-0.0.0.0-inplace

echo "== Coverage of the stoatc library (test modules excluded) =="
# one line per module: name, expressions, alternatives, guards
hpc report "$tix" --hpcdir="$mix" --include="$package:" --per-module \
  | awk '/^-----<module/ { name = $0; sub(/.*\//, "", name); sub(/>-----/, "", name) }
         /guards/        { guards = $1 }
         /alternatives used/ { printf "%-22s expressions %5s  alternatives %5s  guards %5s\n", name, expressions, $1, guards }
         /expressions used/  { expressions = $1 }'
hpc report "$tix" --hpcdir="$mix" --include="$package:"
echo "HTML: $(find dist-newstyle -path '*/hpc/vanilla/html/hpc_index.html')"
