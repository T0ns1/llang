# llang

An interpreter, type checker and LLVM compiler for **L**, a small functional language. Written in OCaml for the Language and Compiler Design course (NOVA FCT, 2026/27).

- **Core:** short-circuit `&&` / `||`, closure conversion, and compiled closures.
- **Extensions:** E7 recursive definitions, E4 records, E5 lists.
- **Report:** [`report.pdf`](report.pdf). Its LaTeX source is in `report/`.

## Requirements

- OCaml 5 with Dune 3.23 or newer, and OUnit2 (`opam install dune ounit2`)
- `clang` from LLVM 15 or newer (the generated IR uses opaque pointers), for compiled code and the tests

## Build

```bash
dune build
```

The executable is `_build/default/bin/main.exe` (`dune install` installs it as `llang`).

## Run the tests

```bash
./test.sh
```

This runs every suite and ends with `ALL SUITES PASSED`, or names the suites that failed:

1. **Unit tests** (`dune test`): 116 OUnit tests.
2. **Our end-to-end tests** (`./run_tests.sh`): the 117 programs in `tests/core`, `tests/closures`, `tests/errors`, `tests/e7`, `tests/e4` and `tests/e5`. Each runs through the interpreter and through the compiler, for 234 runs.
3. **The course's public tests**, in `tests/public/`, for the core and our features (`-f "E4 E5 E7"`). They run in three modes:
   - the type checker, `llang -t`
   - the interpreter, `llang -i`
   - compiled code, `./compile-and-run.sh`

Each suite can also be run on its own:

```bash
dune test
./run_tests.sh                    # add -i or -c for one mode, or folder names: ./run_tests.sh e5
tests/public/run-tests.sh -c "$PWD/_build/default/bin/main.exe -i" -f "E4 E5 E7"
tests/public/run-tests.sh -c "$PWD/compile-and-run.sh" -f "E4 E5 E7"
```

## Command line

| Command | What it does |
|---|---|
| `llang -i prog.lcd` | type check, then interpret, and print the result |
| `llang -i` | interactive prompt: type check and evaluate each line |
| `llang -c prog.lcd` | type check, then compile, writing LLVM IR to standard output (reads standard input if no file) |
| `llang -t prog.lcd` | type check only, and print the program's type |
| `llang -p prog.lcd` | parse, and print the program back, fully parenthesised |
| `llang --cc prog.lcd` | print the program after closure conversion |

To run compiled code:

```bash
./compile-and-run.sh prog.lcd
```

That's the same as `llang -c prog.lcd > prog.ll && clang -w prog.ll -o prog && ./prog`.

Type errors and runtime errors print a message on standard error and exit with status 1.

## Layout

```
bin/main.ml          command line
lib/                 lexer.mll, parser.mly, ast.ml, typing.ml, ast_typed.ml, interpreter.ml,
                     closure_conv.ml, closure_ir.ml, compiler_llvm.ml, llvm_utils.ml,
                     parser_utils.ml, environment.ml, symbols.ml
test/test_llang.ml   unit tests
tests/<dir>/         our end-to-end tests (.lcd program, plus .out expected output or .err expected error)
tests/public/        the course's public test suite and its runner
report/              the report's LaTeX source
```
