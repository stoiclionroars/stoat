#!/usr/bin/env bash
# Golden end-to-end tests for stoatc (decisions S018 Tests, pattern P8).
#
# Each case in cases/ is name.stoat plus exactly one expectation file:
#   name.out  stoatc compiles it, gcc builds it, and the program prints exactly this;
#   name.err  stoatc rejects it with exit code 1 and prints exactly this on stderr.
# Every case runs in its own temporary directory under its bare name, so the
# paths in diagnostics and #line directives do not depend on where the repo is.
#
# Usage: tests/golden/run.sh                         (stoatc from PATH, the dev symlink)
#        STOATC=path/to/stoatc tests/golden/run.sh
# Exit:  0 all passed, 1 some case failed, 2 setup problem.
set -u
shopt -s nullglob

cases_dir="$(cd "$(dirname "$0")" && pwd)/cases"
stoatc="${STOATC:-stoatc}"
if [[ "$stoatc" == */* ]]; then
  stoatc="$(realpath "$stoatc")"        # absolute: each case runs in another directory
fi
if ! command -v "$stoatc" > /dev/null; then
  echo "run.sh: cannot find stoatc ($stoatc); see DEVELOPING.md or set STOATC" >&2
  exit 2
fi

# run_case NAME: runs one case in the current (temporary) directory; prints
# what went wrong and returns non-zero on failure.
run_case() {
  local name="$1"
  cp "$cases_dir/$name.stoat" .
  if [[ -f "$cases_dir/$name.out" ]]; then
    if ! "$stoatc" "$name.stoat" 2> stoatc.err; then
      echo "  stoatc failed:"; cat stoatc.err; return 1
    fi
    timeout 10 ./"$name" > actual.out || { echo "  program failed or timed out"; return 1; }
    diff -u "$cases_dir/$name.out" actual.out
  else
    "$stoatc" "$name.stoat" 2> actual.err
    local status=$?
    if [[ $status -ne 1 ]]; then echo "  expected exit 1, got $status"; return 1; fi
    diff -u "$cases_dir/$name.err" actual.err
  fi
}

sources=("$cases_dir"/*.stoat)
if [[ ${#sources[@]} -eq 0 ]]; then
  echo "run.sh: no cases in $cases_dir" >&2
  exit 2
fi

passed=0
failed=0
for source in "${sources[@]}"; do
  name="$(basename "$source" .stoat)"
  has_out=0; [[ -f "$cases_dir/$name.out" ]] && has_out=1
  has_err=0; [[ -f "$cases_dir/$name.err" ]] && has_err=1
  if [[ $((has_out + has_err)) -ne 1 ]]; then
    echo "FAIL $name: needs exactly one of $name.out, $name.err"
    failed=$((failed + 1)); continue
  fi
  work="$(mktemp -d)"
  if output="$(cd "$work" && run_case "$name" 2>&1)"; then
    echo "ok   $name"; passed=$((passed + 1))
  else
    echo "FAIL $name"; echo "$output"; failed=$((failed + 1))
  fi
  rm -rf "$work"
done

echo "$passed passed, $failed failed"
[[ $failed -eq 0 ]]
