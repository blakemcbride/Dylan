# Dylan

Two implementations of the language described in *Dylan(TM): an
object-oriented dynamic language* (Apple Computer Eastern Research and
Technology, April 1992) — the original prefix-syntax Dylan, before the
language moved to an infix syntax:

- **An interactive implementation in Common Lisp** (`src/`). Dylan is
  compiled to Common Lisp as it is entered, at a read-eval-print loop or a
  file at a time, and run by the Lisp. It is the whole language of the
  manual, with classes and generic functions that change as the program
  runs.
- **A compiler from Dylan to C** (`compiler/`, `runtime/`, `bin/dylanc`).
  A whole, static program becomes a native executable: proper tail calls,
  generic dispatch compiled to decision trees, type inference, inlining
  and unboxed floats, a generational garbage collector (the Memory Pool
  System, or the Boehm-Demers-Weiser collector by choice), and real
  threads. It adds threads, which the manual lacks; macros, which the
  manual also lacks, both implementations add.

The standard both follow is the 1992 manual itself; an annotated copy is in
`manual/Dylan-1992/`. A user manual for this system — a tutorial, the
language, and both implementations — is in `manual/UserManual/`
(`Dylan_User_Manual.pdf`).

The home for this package is **<https://github.com/blakemcbride/Dylan>**.

> **License note up front:** this is *not* open source. Digital's 1992
> notice forbids sale or transfer for compensation. See
> [License](#license) below.

## Origins: what is Thomas and what is new

The project began as a direct translation into Common Lisp of **Thomas**,
the Scheme implementation that Matt Birkholz, Jim Miller and Ron Weiss
wrote in four weeks at Digital Equipment Corporation's Cambridge Research
Laboratory in 1992. Their goals were to learn the language, to publish
readable source, and to write small programs; their README says Thomas
"has no optimizations of any kind. It does not perform well."

Only one part of this system descends from Thomas — the Common Lisp
implementation in `src/` — and it has been heavily changed:

- **Corrected against the manual**, chapter by chapter. `#f` and the empty
  list are distinct objects (in Thomas, on MIT Scheme, they were one);
  modules (design notes 32 and 33) replace Thomas's single namespace;
  keyword checking, sealing, slot options and much else follow the manual.
- **Rebuilt for speed**: generic dispatch through caches, direct calls,
  arithmetic, `element` and iteration done inline, slots read directly.
- **Extended**: macros; streams, `format` and `print-object`, printing as
  the compiler to C prints; `<extended-float>`; a standalone executable,
  `bin/dylan`.
- **Measured**: about half of `src/` (8,900 of 18,400 lines, when last
  measured) is still as first translated; the rest was added or
  rewritten since. The design — Dylan compiled to the host Lisp, a
  runtime library, the read-eval-print loop — is still Thomas's.

Everything else is new, written for this project, with no Thomas code in
it:

- **The compiler to C** (`compiler/`, ~13,300 lines) and **its runtime**
  (`runtime/c`, ~8,600 lines of C; `runtime/dylan`, the library in Dylan,
  ~4,400 lines): native executables, proper tail calls, type inference,
  decision-tree dispatch, inlining, unboxed floats, a generational
  collector and threads. It shares only the reader with the Common Lisp
  implementation, which also runs its macros while compiling. Its programs
  run the benchmarks about 19 times faster than the Common Lisp
  implementation, and beat plain SBCL on 8 of 11
  ([`SpeedComparison.md`](SpeedComparison.md)).
- **The tests**: Thomas tested only the book's examples. The suites in
  `tests/` (~22,100 lines) cover the manual chapter by chapter, the
  compiler, the runtime, stress, and the sanitizers.
- **The benchmarks** (`bench/`) and **the user manual**
  (`manual/UserManual/`).

| | Thomas (1992) | This system |
|---|---|---|
| Implementations | one: Dylan compiled to Scheme | two: to Common Lisp (from Thomas) and to C (new) |
| Host | MIT CScheme, Scheme->C, Gambit | SBCL; GCC or Clang |
| Performance | no optimizations | optimized in both; the C is faster than plain SBCL |
| `#f` and `()` | the same object | distinct, as the manual says |
| Modules | none | design notes 32 and 33 |
| Macros, threads, streams | none | macros and streams in both; threads in C |
| Tests | the book's examples | suites for the manual, the compiler and the runtime |

Thomas's sources are no longer here. Each file of `src/` still records
which Thomas file it grew from (see [`src/README`](src/README)), and
Thomas's 1992 README and release notes are kept as
[`README.thomas`](README.thomas) and [`RELEASE`](RELEASE).

## Quick start

The Common Lisp implementation: build `bin/dylan` once with `make`, then
run it.

```console
$ make
$ bin/dylan

Dylan version 1.3
Entering Dylan read-eval-print-loop.
Leave by typing "(exit)"

? (define-class <point> (<object>)
    (x init-value: 0 init-keyword: x:)
    (y init-value: 0 init-keyword: y:))

;Value: <point>

? (define-method norm ((p <point>))
    (sqrt (+ (* (x p) (x p)) (* (y p) (y p)))))

;Value: norm

? (norm (make <point> x: 3 y: 4))

;Value: 5.0

? dylan:done
```

The compiler to C:

```console
$ cat hello.dyl
(define-method greet ((name <string>))
  (format #t "Hello, ~a!~%" name))
(greet "world")
$ bin/dylanc hello.dyl
$ ./hello
Hello, world!
```

`(sqrt 25)` answers the float `5.0`, not an exact `5`: the manual defines
`sqrt`, `exp`, the trigonometric functions and their kin "as in Common
Lisp", and its examples show them answering floats. Rationals are
otherwise exact.

## Requirements

- **SBCL** for both (developed on 2.6.3). The Common Lisp implementation
  uses nothing SBCL-specific but weak hash tables and weak pointers and one
  query whether a symbol is special, all in `src/compat.lisp` with
  portable fallbacks.
- For the compiler to C, also a C compiler with `musttail` — GCC 15 or
  later, or Clang 13 or later (any C11 compiler will do with
  `--trampoline`). The garbage collector, the Memory Pool System, is in
  the tree (`runtime/mps/`, under its own BSD license). Programs built
  with `dylanc --gc boehm` use the Boehm-Demers-Weiser collector instead,
  which must be installed, built for threads (`libgc` and its headers).

How to install these and build on each platform: [`BUILD.md`](BUILD.md)
(Linux), [`macOS.md`](macOS.md), [`Windows.md`](Windows.md).

The first load compiles the Lisp sources into a `fasl/` directory beside
them; later loads recompile only a changed file and those loaded after it.

## The Common Lisp implementation

There are three ways in.

**Interactive.** Run `bin/dylan`, which `make` builds: SBCL with the whole
system loaded, saved as an executable (`bin/dylan-image`, which the script
`bin/dylan` starts) that starts in the read-eval-print loop. `dylan:done`, `(exit)` or end of file leaves it. Run `make` again after changing
`src/`. To use `dylan` from anywhere, put `bin/` on your `PATH` or link to
it. `bin/dylan < program.dyl` runs a file of Dylan.

Or, in a plain SBCL, load `src/load-dylan.lisp` and call `(dylan:rep)`.
`dylan:done` then returns to the Lisp prompt, and `(dylan:rep)` carries on
where you left off; `(exit)` quits SBCL too.

| | |
|---|---|
| `(dylan:rep)` | start a read-eval-print loop that evaluates Dylan. Errors your Dylan code does not trap reach the Lisp debugger, which offers Dylan's restarts. |
| `(dylan:empty-environment!)` | forget the module variables earlier interactions created |
| `(dylan:in-module name)` | compile later input in module `name` (also typed at the `?` prompt) |

**Compiler to Lisp.** Load `src/load-compiler.lisp`.

| | |
|---|---|
| `(dylan:compile-file in out)` | compile a file of Dylan into a file of Lisp |
| `(dylan:compile-to-file out . forms)` | compile Dylan forms into a file of Lisp |

`dylan:compile-file` shadows the Common Lisp symbol of that name — inside
the `DYLAN` package it compiles Dylan. The forms handed to
`dylan:compile-to-file` must be Dylan forms, with their symbols interned in
the `DYLAN` package; that is what `dylan::dylan-read` produces, and
`dylan:compile-file` reads its input that way for you. A file is compiled
in the module its `module:` header names (design note 33), or in
`dylan-user`.

**Runtime only.** Load `src/load-runtime.lisp`, then `load` the Lisp files
the compiler produced. They are ordinary Common Lisp that calls only the
runtime. (`load-runtime.lisp` and `load-compiler.lisp` are kept for
Thomas's three ways in, but each loads the whole system, as
`load-dylan.lisp` does.)

```console
$ sbcl --eval '(load "src/load-compiler.lisp")' \
       --eval '(dylan:compile-file "program.dyl" "program.lisp")'
$ sbcl --eval '(load "src/load-runtime.lisp")' --eval '(load "program.lisp")'
```

**Modules**, in both implementations, follow design note 32, written in
prefix form:

```lisp
(define-module graphics (use dylan) (create draw-line erase-line))
(define-module lines
  (use dylan)
  (use graphics import: (draw-line (erase-line => erase))))
```

A `use` clause takes `import:`, `exclude:`, `prefix:`, `rename:` and
`export:`; `export` and `create` clauses name the variables a module
offers. `dylan` holds the predefined variables, and `dylan-user`, which
uses it, is where code goes by default.

## The compiler to C

```console
$ bin/dylanc hello.dyl          # makes ./hello
$ bin/dylanc -o app a.dyl b.dyl # several files, in order, one program
$ bin/dylanc -h                 # the options: -O0..-O3, -Os, --lto, --whole, -g, -k, -C, -E, ...
```

A program is compiled whole, together with the library (`runtime/dylan`,
written in Dylan) and a small runtime in C (`runtime/c`). The generated C
is `NAME.c` (data, dispatch and `main`), `NAME-MODULE.c` for each module's
functions, and `NAME.h`; `-k` keeps it, and its `#line` directives point
to the Dylan source. The library's functions, `NAME-dylan.c`, are the same
for most programs, so they are compiled once for each C compiler and set
of options and kept in `runtime/build/library/`; `-Os` and `--whole`
compile the library with the program instead, keeping only what the
program can reach. `-g` builds for debugging, with every inline operation
checking its arguments.

How it works, phase by phase, and how fast and small its programs are, is
in [`CompilerPlan.md`](CompilerPlan.md).

**Macros** (an extension; the 1992 manual has none; both implementations
have them) are Common Lisp's kind, expanded while compiling:

```lisp
(define-macro swap! (a b)
  (bind ((tmp (gensym)))
    `(bind ((,tmp ,a)) (set! ,a ,b) (set! ,b ,tmp))))
```

`define-macro`, at top level, makes a variable of the module a macro: a
call of it is replaced by the value of its body, run with its parameters (a
method's parameter list) bound to the argument forms. The expansion's names
mean what they mean where it is used; `(gensym)` answers a name no program
can write. Macros are exported and imported as variables are, and a local
variable of the same name hides one. The bodies run in the Common Lisp
implementation of Dylan, with its library, `gensym`, and what
`(define-for-macros form ...)` defines — forms run only while compiling.
In both implementations they run in an environment of their own, apart
from the program. `dylanc -E` writes each use of a macro and its
expansion.

**Threads** (an extension): `make-thread` with a function of no arguments,
`join-thread` (which answers its values), `current-thread` and
`thread-yield`; `<lock>` and `<recursive-lock>` with `with-lock`;
`<condition-variable>`; `<atomic-integer>`; `define-thread-variable` and
`dynamic-bind`. A condition a thread does not handle ends it, and
`join-thread` signals a `<thread-error>` holding it.

What a static program cannot do, which the 1992 manual allows:

- **Change its classes or generic functions while running:** `add-method`,
  `remove-method`, `add-slot`, `remove-slot`, `freeze-methods` and
  `(setter direct-superclasses)` are reported when compiling. A `<generic-function>` made by `make` is given
  methods only by `define-method` of a variable that holds it.
- **Specializers or superclasses known only when running:** each must be
  a class or singleton the compiler can find — a literal, a constant
  variable, `(singleton x)` or `(make <singleton> object: x)` of a
  constant. A `define-slot` owner may be any singleton, but a class owner
  must be known when compiling.
- **Define a class, or a module, twice.**
- **Generic functions defined in an order known only when running:** a
  generic function's parameter list is that of its first definition to
  run, and definitions that are not congruent are refused when compiling
  if which of them runs first is known only when the program runs.
- **Make classes:** `(make <class> ...)` is an error when it runs.
- **Bignums and complex numbers:** integers are 63 bits (overflow is an
  error), and `<complex>` has no instances of its own: `make-rectangular`,
  `make-polar` and `make` of `<complex>` are an error unless the imaginary
  part or the angle is an exact zero.
- **Evaluate or load code while running,** or call `gensym`, which is for
  macros while compiling.
- **Quote other objects from a macro:** an expansion may quote numbers,
  characters, strings, symbols, booleans, and lists and simple object
  vectors of them. One that quotes a range, table, deque, stretchy vector,
  array, class or function its macro's body made is reported when
  compiling ("a compiled program cannot have … as a constant").

## Testing

The Common Lisp implementation runs the examples from the Dylan book,
`dylan-examples.dyl`:

```console
$ cd src
$ sbcl --eval '(load "load-dylan.lisp")' \
       --eval '(load "full-test.lisp")' \
       --eval '(dylan:test-examples)'
```

The expected results are in `src/reference/`, the transcripts Thomas
produced from the same file in 1992. Where they and the manual disagree,
the manual decides; the few remaining differences are listed in
[`src/README`](src/README).

The compiler to C has its own suites. Each `run.lisp` takes a mode:
`quick`; the default, `all` — gcc and clang, with `musttail` and with
trampolines; `whole`, as `quick` but with the library compiled with each
program; `gc-stress`; `address`, for AddressSanitizer and
UndefinedBehaviorSanitizer; or `thread`, for ThreadSanitizer.

```console
$ sbcl --script tests/conformance/run.lisp  # the manual's examples, chapter by chapter
$ sbcl --script tests/codegen/run.lisp      # the compiler's own
$ sbcl --script tests/stress/run.lisp       # 10^8 tail calls; many threads
$ sh tests/driver/run.sh                    # bin/dylanc
$ make -C runtime test                      # the C runtime
$ sbcl --script tests/interpreter/run.lisp  # the compiler's test programs, in the Common Lisp implementation
```

## Benchmarks

`bench/benchmarks.dyl` holds small Dylan programs (tables, sorting,
strings, deques, stretchy vectors, ranges, non-local exits, conditions,
`next-method` chains, recursion, floating point), `bench/reference.lisp`
the same programs in plain Common Lisp, and `bench/reference.c` the same
in plain C.

```console
$ sbcl --script bench/run.lisp            # the Common Lisp implementation against plain Lisp
$ sbcl --script bench/run.lisp table tak  # just these
$ sbcl --script bench/run-c.lisp          # the compiler to C against C and plain Lisp
```

Each line gives the best of three runs for each, their ratios, and
`MISMATCH` if they answered differently.

## Differences from the 1992 manual

**Different behavior**

- **Modules** are declared as design note 32 describes; the 1992 manual
  left that to the programming environment.
- **Backquote.** Chapter 3 defers it to "a separate section of this
  manual" that the manual does not contain, so `` ` ``, `,` and `,@` follow
  the usual Lisp rules, nesting included.
- **`map-into`** passes the function only the source collections'
  elements, as chapter 12's prose and design note 27 say. The chapter's
  one example, `(map-into x + '(1 2 3 4))` answering `(101 102 203 204)`,
  also passes the target's; here it answers `(1 2 3 4)`.
- **Irrational functions** (`sqrt`, `exp`, the trigonometric functions)
  answer floats for exact arguments, as in Common Lisp and the manual's
  examples.
- **`case` and `select`:** a clause of `else:` or `#t` must be the last;
  chapter 8 does not say where it goes. One before another clause is an
  error ("case: the else: clause must be the last"), when compiling in
  the compiler to C.

**Additions**

- Printing: `display`, `newline`, `print`, `write-line`, `write` and
  `pp`, and the generic function `print-object`, to which programs add
  methods. Both implementations print every object the same way.
- Streams (the manual uses them but does not define them): `<stream>`,
  `*standard-output*`, `*standard-error*`, `<string-stream>` with
  `stream-contents`, and `format`; every printing function takes
  `stream:`.
- In the Common Lisp implementation, `lisp-variable` and `lisp-procedure`
  reach Common Lisp values and functions from Dylan. Lisp's `NIL` arrives
  as the empty list, not `#f`.
- In the compiler to C: threads, above. Macros, above, are in both.

## Repository layout

| | |
|---|---|
| `src/` | the Common Lisp implementation — 41 Lisp files, ~19,900 lines |
| `Makefile` | builds `bin/dylan`, the Common Lisp implementation: the executable `bin/dylan-image` and the script `bin/dylan` that starts it (`src/build-dylan.lisp`); `make distclean` (or `realclean`) removes everything built |
| `src/README` | how it works, and which Thomas file each file grew from |
| `src/reference/` | Thomas's 1992 transcripts of the examples, the baseline its tests compare with |
| `dylan-examples.dyl` | the examples from the Dylan book |
| `compiler/` | the compiler to C, in Common Lisp — ~13,300 lines |
| `bin/dylanc` | its command line |
| `runtime/` | its runtime: C (`runtime/c`) and the library in Dylan (`runtime/dylan`) |
| `tests/` | its tests |
| `bench/` | benchmarks against plain Common Lisp and C |
| `BUILD.md`, `macOS.md`, `Windows.md` | building and running on Linux, macOS and Windows |
| `CompilerPlan.md` | the compiler's design, phase by phase, and where it stands |
| `SpeedComparison.md` | the benchmarks in plain SBCL, the Common Lisp implementation and the compiler to C |
| `manual/UserManual/` | the user manual — a tutorial, the language, both implementations (LaTeX; `make` builds the PDF) |
| `manual/Dylan-1992/` | the 1992 manual, annotated |
| `examples-from-book.text` | the raw extraction the examples were edited from |
| `README.thomas` | the original 1992 Thomas README |
| `RELEASE` | Thomas's 1992 release notes |
| `LICENSE` | Digital's notice, and what it permits |

## License

**This is source-available software, not open source.**

The original Thomas system is Copyright 1992 Digital Equipment Corporation;
the Common Lisp implementation in `src/`, which began as a translation of
it, is Copyright 2026 Blake McBride and is a derivative work of it.
Digital's terms govern the whole. In brief, they allow use, modification,
and redistribution at no charge to recipients who accept the same terms,
but **not sale or transfer for compensation** — which is why the notice
meets neither the Open Source Definition nor the Free Software Definition,
and is incompatible with the GPL and with MIT, BSD and Apache. See
[`LICENSE`](LICENSE).

Digital's notice also requires that it appear in all copies, derivative
works and modified versions, and any portion thereof. It does, in
[`LICENSE`](LICENSE) and at the head of every file that came from Thomas.
Please keep it there.

Putting any of this under a different license would need permission from the
present owner of Digital's copyright, by way of the Compaq (1998) and
Hewlett-Packard (2002) acquisitions and the 2015 Hewlett-Packard split.

## Credits

Thomas was written in four weeks by Matt Birkholz, Jim Miller and Ron Weiss
at Digital Equipment Corporation's Cambridge Research Laboratory, with
contributions from Joel Bartlett, Marc Feeley, Guillermo Rozas and Ralph
Swick. Their goals, in their own order of priority, were to learn about the
language by implementing it from the book, to help others learn from
readable source, and to write small programs in it. This project began
from their work.

The language is Apple's, from the 1992 book. The 1992 authors were careful
to name their system Thomas rather than Dylan, noting in the original
[`README.thomas`](README.thomas) that they had not received approval for
the trademark; this project uses the name Dylan for its package and entry
points.
