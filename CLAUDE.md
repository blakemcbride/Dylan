# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

Two implementations of 1992 prefix-syntax Dylan, both hosted on SBCL:

- **L** — the interactive Common Lisp implementation (`src/`, built as `bin/dylan`). Dylan is compiled to Common Lisp a form at a time and run by the Lisp. Descends from Thomas (DEC, 1992).
- **C** — the whole-program compiler to C (`compiler/`, `runtime/`, `bin/dylanc`). A static program becomes a native executable.

The standard for both is the 1992 manual, `manual/Dylan-1992/book.annotated` (read-only reference; never edit anything under `manual/Dylan-1992/`). Thomas and the transcripts in `src/reference/` are not an oracle: where they and the manual disagree, the manual decides. L and C must behave identically except for the static-program limits listed in `README.md` ("What a static program cannot do") and threads, which only C has.

The user manual for this system is `manual/UserManual/` (LaTeX; `make -C manual/UserManual`). Its PDF is checked in.

## Commands

```console
make                         # build bin/dylan (rerun after changing src/)
make clean                   # remove bin/dylan and src/fasl
make distclean               # also compiler/fasl, runtime/build, bench/build
make -C runtime              # build the C runtime (dylanc does this itself on first use)
bin/dylan < program.dyl      # run a file in L
bin/dylanc [-o out] a.dyl    # compile with C; bin/dylanc -h lists options (-k keeps the C, -E shows macro expansions, -g checks inline operations)
```

Fasls are cached in `src/fasl/` and `compiler/fasl/`, and the compiled library and runtime variants in `runtime/build/`; all are rebuilt when stale.

### Tests

```console
# L: the book's examples against src/reference/
cd src && sbcl --eval '(load "load-dylan.lisp")' --eval '(load "full-test.lisp")' --eval '(dylan:test-examples)'

# C
sbcl --script tests/conformance/run.lisp quick   # the manual, chapter by chapter (ch02..ch18)
sbcl --script tests/codegen/run.lisp quick       # the compiler's own cases
sbcl --script tests/stress/run.lisp quick        # deep tail calls, many threads
sbcl --script tests/front-end/run.lisp           # front end ("print" shows actual output)
sbcl --script tests/ir/run.lisp                  # IR ("print" shows actual output)
sh tests/driver/run.sh                           # the bin/dylanc command line
make -C runtime test                             # the C runtime

# L, on C's test programs — the parity check
sbcl --script tests/interpreter/run.lisp
```

The conformance, codegen and stress runners take `[mode] [file.lisp ...] [test ...]`, so a single case file or test runs alone:

```console
sbcl --script tests/codegen/run.lisp quick cases-objects.lisp
sbcl --script tests/codegen/run.lisp quick arithmetic
sbcl --script tests/interpreter/run.lisp cases-objects.lisp arithmetic
```

Modes: `quick` (gcc with `musttail`); the default `all` (gcc and clang, each with `musttail` and with trampolines — much longer); `whole` (library compiled with each program); `gc-stress`; `address` (ASan + UBSan); `thread` (TSan). The suites call `gcc` and `clang` by name, not `$CC`. Anything beyond `quick` is a long run.

A test case is `(name "dylan source" "expected stdout" [:error "text"] [:compile-error ...] [:compiler-only t])` (format documented at the top of `tests/codegen/cases.lisp` and `tests/interpreter/run.lisp`). The same case files drive both implementations, so a change to either one should be run through both `tests/codegen` and `tests/interpreter`. `:compiler-only t` marks what L does not do by design (63-bit integers, static-program errors, threads); `tests/interpreter/cases.lisp` holds programs C does not support.

### Benchmarks

```console
sbcl --script bench/run.lisp [name ...]   # L against plain Lisp
sbcl --script bench/run-c.lisp            # C against plain C and plain Lisp
make bench BENCH_SCALE=1                  # all three compared
```

## Architecture

### L (`src/`)

`load-dylan.lisp` loads everything in order; `build-dylan.lisp` saves the image as `bin/dylan`. `comp-*.lisp` and `compiler.lisp` translate Dylan forms to Common Lisp; `runtime-*.lisp` is the library; `generic.lisp` is cached generic dispatch; `runtime-fast-paths.lisp` is inline arithmetic, `element` and iteration behind guards; `comp-module.lisp` is modules (design notes 32 and 33); `compat.lisp` holds the reader (`dylan-read`) and the only SBCL-specific code. `src/README` maps each file to its Thomas ancestor and explains the Scheme-to-Lisp conventions that still shape the code. Files that came from Thomas carry Digital's license notice at the head — keep it.

### C (`compiler/`, `runtime/`)

Pipeline (`CompilerPlan.md` describes each phase and where it stands):

```
.dyl → reader (shared with L) → modules, macros → core forms   compiler/front/
     → ANF IR, analysis, contification, exits/cleanups          compiler/ir/
     → classes and dispatch trees, known calls, inlining,
       type inference/unboxing, tree shaking, C emission        compiler/backend/
     → cc + runtime/build/libdylan.a → executable               compiler/driver.lisp
```

- The compiler shares only the reader with L, but it loads L to run macro bodies at compile time (`define-macro`, `define-for-macros`), in an environment separate from the program.
- The program is compiled whole with the library. Because nothing changes at run time, every class and generic is effectively sealed: dispatch is resolved at compile time or emitted as a decision tree, with no caches.
- The library is mostly Dylan (`runtime/dylan/NN-*.dyl`, compiled in numeric order by this compiler) over a small C core (`runtime/c`: object model, GC glue, threads, numbers, exits, conditions, printer core). So a library function exists twice — in `src/runtime-*.lisp` for L and in `runtime/dylan/*.dyl` for C — and a behavior fix usually needs both.
- Generated C is `NAME.c` (data, dispatch, `main`), `NAME-MODULE.c` per module, `NAME.h`. The library's C is cached per C compiler and option set in `runtime/build/library/`; `-Os` and `--whole` compile it with the program instead.
- Tail calls use `musttail` (GCC 15+, Clang 13+) or `--trampoline`; both paths are tested. GC is the Memory Pool System (`runtime/mps/`, vendored, own BSD license — not project code) or Boehm with `--gc boehm`.
- `compiler/driver.lisp` knows the runtime-library variants (sanitizers, trampoline, GC) and builds them via `runtime/Makefile` with `VDIR`/`VFLAGS`.

## Conventions

- Both `bin/dylan` and `bin/dylanc` run SBCL with a 1 GB control stack; the interpreter suite re-executes itself with that stack and an 8 GB heap ceiling to match.
- Deliberate deviations from and additions to the manual are listed in `README.md` ("Differences from the 1992 manual") and `src/README`; update them when behavior changes, but do not log fixed bugs there.
- `VERSION` holds the version that `bin/dylan` prints.
- `.blake/Bugs*.md` are local analysis notes, ignored by git.
- License: source-available under Digital's 1992 terms, not open source (`LICENSE`).
