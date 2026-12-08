#!/bin/sh
# compile-and-run.sh FILE: compile an L program with llang -c, build the LLVM IR
# with clang, and run it. Its exit status is the program's (non-zero if
# llang or clang fails). Used by tests/public/run-tests.sh for compiled code.
here=$(cd "$(dirname "$0")" && pwd)
dir=$(mktemp -d)
trap 'rm -rf "$dir"' EXIT
"$here/_build/default/bin/main.exe" -c "$1" > "$dir/prog.ll" || exit 1
clang -w -o "$dir/prog" "$dir/prog.ll" || exit 1
"$dir/prog"
