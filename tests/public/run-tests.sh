#!/usr/bin/env bash
# Runs the public test suite of the LCD project against your implementation.
# See README.md for the conventions and for examples.

usage() {
  cat <<'EOF'
Usage: ./run-tests.sh -c COMMAND [-m MODE] [-f FEATURES] [-t SECONDS] [-v] [DIR...]

  -c COMMAND   command that handles one program; the program's path is added
               as its last argument.
                 mode run:   type check and run the program (interpret it, or
                             compile and execute it), printing its output;
                 mode types: type check the program and print its type.
               Examples:  -c "llang -i"   -c "./compile-and-run.sh"   -c "llang -t"
  -m MODE      run (default) or types
  -f FEATURES  the extensions you implemented, e.g. "E1 E2 E7 E10". Write
               E9-hm for Hindley-Milner inference.
               Tests that need other features are skipped.
  -t SECONDS   time limit per test (default 10; needs timeout or gtimeout)
  -v           show the expected and the actual output of failing tests
  DIR...       test directories to run (default: the whole suite)
EOF
}

COMMAND=
MODE=run
FEATURES=
LIMIT=10
VERBOSE=0
while getopts "c:m:f:t:vh" opt; do
  case $opt in
    c) COMMAND=$OPTARG ;;
    m) MODE=$OPTARG ;;
    f) FEATURES=$OPTARG ;;
    t) LIMIT=$OPTARG ;;
    v) VERBOSE=1 ;;
    *) usage; exit 2 ;;
  esac
done
shift $((OPTIND - 1))

if [ -z "$COMMAND" ] || { [ "$MODE" != run ] && [ "$MODE" != types ]; }; then
  usage
  exit 2
fi

# Features implied by others.
HAVE=" $FEATURES "
case $HAVE in *" E2 "*) HAVE="$HAVE E1 " ;; esac
case $HAVE in *" E9-hm "*) HAVE="$HAVE E9 " ;; esac

TIMEOUT=
if command -v timeout >/dev/null 2>&1; then
  TIMEOUT="timeout $LIMIT"
elif command -v gtimeout >/dev/null 2>&1; then
  TIMEOUT="gtimeout $LIMIT"
fi

HERE=$(cd "$(dirname "$0")" && pwd)
[ $# -eq 0 ] && set -- "$HERE"

passed=0
failed=0
skipped=0
STDERR=$(mktemp)
trap 'rm -f "$STDERR"' EXIT

fail() {   # test, reason, expected, actual
  failed=$((failed + 1))
  echo "FAIL $1: $2"
  if [ "$VERBOSE" = 1 ]; then
    if [ -n "$3$4" ]; then
      echo "  expected:"
      printf '%s\n' "$3" | sed 's/^/    | /'
      echo "  actual:"
      printf '%s\n' "$4" | sed 's/^/    | /'
    fi
    if [ -s "$STDERR" ]; then
      echo "  stderr:"
      head -5 "$STDERR" | sed 's/^/    | /'
    fi
  fi
}

while IFS= read -r test; do
  name=${test#"$HERE"/}
  category=$(basename "$(dirname "$test")")

  missing=
  for f in $(cat "${test%.lcd}.req" 2>/dev/null); do
    case $HAVE in *" $f "*) ;; *) missing="$missing $f" ;; esac
  done
  if [ -n "$missing" ]; then
    skipped=$((skipped + 1))
    continue
  fi

  actual=$(eval "$TIMEOUT $COMMAND \"\$test\"" </dev/null 2>"$STDERR")
  status=$?
  if [ $status = 124 ] && [ -n "$TIMEOUT" ]; then
    fail "$name" "timed out after ${LIMIT}s"
    continue
  fi

  expected=
  if [ "$MODE" = types ]; then
    [ -f "${test%.lcd}.type" ] && expected=$(cat "${test%.lcd}.type")
  else
    [ -f "${test%.lcd}.out" ] && expected=$(cat "${test%.lcd}.out")
  fi

  case $MODE/$category in
    run/ok)
      if [ $status != 0 ]; then
        fail "$name" "exit status $status, expected 0" "$expected" "$actual"
      elif [ "$actual" != "$expected" ]; then
        fail "$name" "wrong output" "$expected" "$actual"
      else
        passed=$((passed + 1))
      fi ;;
    run/runtime-errors)
      if [ $status = 0 ]; then
        fail "$name" "expected a runtime error (non-zero exit status)" "$expected" "$actual"
      elif [ "$actual" != "$expected" ]; then
        fail "$name" "wrong output before the runtime error" "$expected" "$actual"
      else
        passed=$((passed + 1))
      fi ;;
    types/ok)
      if [ $status != 0 ]; then
        fail "$name" "rejected a well-typed program" "$expected" "$actual"
      elif [ -f "${test%.lcd}.type" ] && [ "$actual" != "$expected" ]; then
        fail "$name" "wrong type" "$expected" "$actual"
      else
        passed=$((passed + 1))
      fi ;;
    types/runtime-errors)
      if [ $status != 0 ]; then
        fail "$name" "rejected a well-typed program" "" "$actual"
      else
        passed=$((passed + 1))
      fi ;;
    */type-errors)
      if [ $status = 0 ]; then
        fail "$name" "accepted an ill-typed program" "" "$actual"
      else
        passed=$((passed + 1))
      fi ;;
    *)
      echo "SKIP $name: not in ok/, type-errors/ or runtime-errors/"
      skipped=$((skipped + 1)) ;;
  esac
done < <(find "$@" -name '*.lcd' | sort)

echo "$passed passed, $failed failed, $skipped skipped"
[ $failed = 0 ]
