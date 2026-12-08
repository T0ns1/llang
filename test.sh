#!/usr/bin/env bash
# test.sh: build llang and run every test suite.
#   1. unit tests (dune test)
#   2. our end-to-end tests in tests/<dir>/, interpreter and compiler (run_tests.sh)
#   3. the course's public tests in tests/public/, for the core and our
#      extensions E4 E5 E7: type checker (llang -t), interpreter (llang -i)
#      and compiled code (compile-and-run.sh)
# Exits with status 1 if any suite fails.

set -u
cd "$(dirname "$0")"
FEATURES="E4 E5 E7"
LLANG="$PWD/_build/default/bin/main.exe"
failed=()

section() { printf '\n==== %s ====\n' "$1"; }
check() { # check <name> <command...>: run a suite, remember it if it fails
  local name=$1; shift
  "$@" || failed+=("$name")
}

section "build"
dune build 2>&1 | grep -v '^ld: warning' >&2
[ -x "$LLANG" ] || { echo "build failed" >&2; exit 1; }

section "unit tests (dune test)"
check "unit tests" bash -c "dune test --force 2>&1 | tail -n 2; exit \${PIPESTATUS[0]}"

section "our end-to-end tests (run_tests.sh)"
check "run_tests.sh" bash -c './run_tests.sh | tail -n 1; exit ${PIPESTATUS[0]}'

section "public tests: types (llang -t)"
check "public types" tests/public/run-tests.sh -m types -c "$LLANG -t" -f "$FEATURES"
section "public tests: interpreter (llang -i)"
check "public interpreter" tests/public/run-tests.sh -c "$LLANG -i" -f "$FEATURES"
section "public tests: compiled (compile-and-run.sh)"
check "public compiled" tests/public/run-tests.sh -c "$PWD/compile-and-run.sh" -f "$FEATURES"

echo
if [ ${#failed[@]} -eq 0 ]; then echo "ALL SUITES PASSED"; else echo "FAILED: ${failed[*]}"; exit 1; fi
