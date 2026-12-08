# LCD 2026/27 project — public test suite

Programs with their expected results, for the core of L and for every extension in the project statement. Run them with `run-tests.sh` against your interpreter, your type checker and your compiled code.

## Layout

```
core/                 the mandatory core
E1-references/        one directory per extension
E2-imperative/
…
E12-gc/
combined/             programs that use several extensions together
run-tests.sh
TESTS.md              what each test checks
```

Each directory has up to three subdirectories:

| Directory | Contents | A test passes when… |
|---|---|---|
| `ok/` | well-typed programs, with the expected output in `.out` (core programs also have their type in `.type`) | the program exits with status 0 and prints exactly `.out` |
| `type-errors/` | ill-typed programs | the program is rejected (non-zero exit status) before it runs |
| `runtime-errors/` | well-typed programs that fail at run time | the program prints exactly `.out` (often nothing), then exits with a non-zero status |

L has no comments, so the test files contain only the program. Next to each extension test, a `.req` file lists the features it needs: for example, `list_map.req` contains `E5 E7`. Core tests have no `.req` file. The runner skips the tests whose features you did not implement. [TESTS.md](TESTS.md) says what each test checks.

- E2 implies E1.
- The Hindley–Milner variant of E9 has its own name, `E9-hm`, and implies `E9`.

## Conventions

These come from the project statement:

- A program prints its value followed by a newline: integers in decimal, `true`/`false`, `<fun>` for functions, and nothing for `()`.
- `print e` writes the value of `e` without a newline; `println e` adds one. Both accept `int` and `bool` only.
- Type errors and runtime errors print a message on standard error and exit with a non-zero status. The tests do not look at the message.
- Integers are 32-bit; division truncates toward zero. No test overflows.
- Trailing newlines at the end of the output are ignored when comparing.

## Running the tests

`-c` gives the command that handles one program; the runner appends the program's path to it. `-f` lists the extensions you implemented.

Interpreter:

```bash
./run-tests.sh -c "llang -i" -f "E1 E2 E7"
```

Type checker only, if your tool has an option that type checks a program and prints its type without running it (the statement does not require one; `-t` below is an example). This checks `.type` for the core, and accept/reject for everything:

```bash
./run-tests.sh -m types -c "llang -t" -f "E1 E2 E7"
```

Compiled code: the command must compile the program and then run the result. When that takes several steps, put them in a script so that the exit status and the time limit apply to the whole pipeline. For example, for LLVM with a C runtime:

```sh
#!/bin/sh
# compile-and-run.sh FILE: compile an L program, link it with the runtime, run it.
set -e                                  # stop, with a non-zero status, if compilation fails
dir=$(mktemp -d)
llang -c "$1" > "$dir/prog.ll"          # adapt to how your compiler emits code
clang -w -o "$dir/prog" "$dir/prog.ll" runtime.c
exec "$dir/prog"                        # the program's own exit status is the result
```

```bash
./run-tests.sh -c "./compile-and-run.sh" -f "E1 E2 E7"
```

Other options:

- `-v` shows the expected and the actual output (and the start of standard error) for each failure.
- `-t SECONDS` changes the time limit per test (10 s by default).
- Give one or more directories to run only part of the suite, e.g. `./run-tests.sh -c "llang -i" core E7-recursion`.

## Extensions that are tested differently

- **E9 (type inference).** Use `-f E9` for the bidirectional variant or `-f E9-hm` for Hindley–Milner. The bidirectional tests also pass under Hindley–Milner.
- **E10 (JIT).** Run the whole suite with your JIT enabled, e.g. `-c "llang -i --jit"`. `E10-jit/ok/` holds the benchmarks for your report: time them with `-i`, with `--jit` and compiled ahead of time.
- **E11 (optimizations).** Run the whole suite on compiled code with `-O`. `E11-optimizations/` adds programs with optimization opportunities and programs that an unsound optimization would break.
- **E12 (garbage collection).** Run `E12-gc/` with your runtime configured for a small heap (1 MB, say), and report peak memory: `/usr/bin/time -l` on macOS, `/usr/bin/time -v` on Linux. Without a working collector these programs need far more memory than that.

## Your own tests

Put your own tests in your project using the same layout (`ok/`, `type-errors/`, `runtime-errors/`, with `.out` files, and `.req` files where needed). The runner accepts any directory: `./run-tests.sh -c "llang -i" ../my-tests`.
