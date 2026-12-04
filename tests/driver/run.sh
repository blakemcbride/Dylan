#!/bin/sh
# Copyright 2026 Blake McBride.  See ../../LICENSE.
#
# Tests of the compiler's command line, bin/dylanc (CompilerPlan.md,
# Phase 10), and of bin/dylan reading a file:  sh tests/driver/run.sh
# (bin/dylan is built by make)

here=$(dirname "$(readlink -f "$0")")
dylanc="$here/../../bin/dylanc"
dylan="$here/../../bin/dylan"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cd "$work" || exit 1

checks=0
failures=0
check() {   # check DESCRIPTION COMMAND...
    description=$1; shift
    checks=$((checks + 1))
    if ! "$@" >/dev/null 2>&1; then
        failures=$((failures + 1))
        echo "FAIL $description"
    fi
}
output_is() {   # output_is EXPECTED COMMAND...
    want=$1; shift
    [ "$("$@" 2>&1)" = "$want" ]
}

cat > greet.dyl <<'EOF'
(define-method greet (name) (format #t "Hello, ~a!~%" name))
EOF
cat > main.dyl <<'EOF'
(greet "world")
(print (+ 1.5 (* 2 3)))
EOF
cat > module.dyl <<'EOF'
(define-module counting (use dylan) (export count-to))
EOF
cat > counting.dyl <<'EOF'
module: counting

(define count-to (method (n) (for ((i 0 (+ i 1))) ((= i n) i))))
EOF
cat > use.dyl <<'EOF'
(define-module app (use dylan) (use counting))
EOF
cat > app.dyl <<'EOF'
module: app

(print (count-to 5))
EOF
cat > macmods.dyl <<'EOF'
(define-module macros (use dylan) (export repeat))
(define-module user (use dylan) (use macros))
EOF
cat > macdef.dyl <<'EOF'
module: macros

(define-macro repeat (n #rest body)
  (bind ((i (gensym)))
    `(dotimes (,i ,n) ,@body)))
EOF
cat > macuse.dyl <<'EOF'
module: user

(repeat 3 (print 'hi))
EOF
printf '(print (car 5))\n' > fails.dyl
printf '(foo\n' > bad.dyl
expected=$(printf 'Hello, world!\n7.5')

check "build, default name" "$dylanc" greet.dyl main.dyl
check "run" output_is "$expected" ./greet
check "no C left" test ! -e greet.c -a ! -e greet.h -a ! -e greet-dylan.c
check "-o" "$dylanc" -o hello greet.dyl main.dyl
check "-o runs" output_is "$expected" ./hello
# Its header is dylan.h, which the C must not take for the runtime's
check "-o dylan" "$dylanc" -k -o dylan greet.dyl main.dyl
check "-o dylan runs" output_is "$expected" ./dylan
check "-k" "$dylanc" -k -o kept greet.dyl main.dyl
check "-k keeps the C" test -f kept.c -a -f kept.h -a -f kept-dylan.c -a -f kept-dylan-user.c
check "#line to the source" grep -q '#line 1 ".*greet.dyl"' kept-dylan-user.c
check "#line back to the C" grep -q '#line [0-9]* ".*kept-dylan-user.c"' kept-dylan-user.c
check "#line again for each statement" grep -q '^#line [0-9]*$' kept-dylan-user.c
check "--no-lines" "$dylanc" -k --no-lines -o nolines greet.dyl main.dyl
check "--no-lines writes none" sh -c '! grep -q "#line" nolines-dylan-user.c'
check "-C" "$dylanc" -C -o conly greet.dyl main.dyl
check "-C writes C only" test -f conly.c -a ! -e conly
check "-C C compiles by hand" sh -c "cc -O2 -std=c11 -pthread -DDY_MPS -I'$here/../../runtime/c' -I'$here/../../runtime/mps/code' conly.c conly-dylan.c conly-dylan-user.c '$here/../../runtime/build/libdylan.a' -lm -lpthread -o byhand"
check "-C C runs" output_is "$expected" ./byhand
check "--gc mps" "$dylanc" --gc mps -o withmps greet.dyl main.dyl
check "--gc mps runs" output_is "$expected" ./withmps
check "--gc boehm" "$dylanc" --gc boehm -o withboehm greet.dyl main.dyl
check "--gc boehm runs" output_is "$expected" ./withboehm
cat > oom.dyl <<'EOF'
(print (handler-case (make <vector> size: 576460752303423487)
         ((<error> condition: c) (format #f "~a" c))))
EOF
check "--gc boehm out of memory" "$dylanc" --gc boehm -o oomboehm oom.dyl
check "--gc boehm out of memory, no warnings" output_is '"out of memory"' ./oomboehm
# A heap full of small objects is reported, and the program ends
# (Bugs07 C4)
cat > oomsmall.dyl <<'EOF'
(define-method grow (l n) (if (= n 0) l (grow (cons n l) (- n 1))))
(print (handler-case (size (grow '() 400000000))
         ((<error> condition: c) (format #f "caught: ~a" c))))
EOF
"$dylanc" --gc boehm -o oomsmallb oomsmall.dyl >/dev/null 2>&1
(ulimit -v 1000000; timeout 120 ./oomsmallb) > oomsmall.out 2>&1; status=$?
check "--gc boehm a heap of small objects full" sh -c "test $status = 1 && printf 'Dylan error: out of memory\n' | cmp -s - oomsmall.out"
# And with the MPS, at once, not after the MPS has collected in an
# emergency for ever, nor killed by the kernel in a cgroup (Bugs07 C3)
"$dylanc" -o oomsmallm oomsmall.dyl >/dev/null 2>&1
(ulimit -v 1000000; timeout 60 ./oomsmallm) > oomsmall.out 2>&1; status=$?
check "a heap of small objects full" sh -c "test $status = 1 && printf 'Dylan error: out of memory\n' | cmp -s - oomsmall.out"
if systemd-run --user --scope -q true >/dev/null 2>&1; then
    timeout 60 systemd-run --user --scope -q -p MemoryMax=1G -p MemorySwapMax=0 \
        ./oomsmallm > oomsmall.out 2>&1; status=$?
    check "a heap of small objects full, in a cgroup" sh -c "test $status = 1 && printf 'Dylan error: out of memory\n' | cmp -s - oomsmall.out"
    # A large request past the heap limit (a quarter of the cgroup's
    # memory) is refused before it is made, as the error a handler can
    # catch, and the program goes on (Bugs08 C10)
    cat > oomlarge.dyl <<'EOF'
(print (handler-case (size (make <vector> size: 50000000))
         ((<error> condition: c) (format #f "~a" c))))
(print (size (make <vector> size: 1000000)))
EOF
    "$dylanc" -o oomlarge oomlarge.dyl >/dev/null 2>&1
    timeout 60 systemd-run --user --scope -q -p MemoryMax=1G -p MemorySwapMax=0 \
        ./oomlarge > oomlarge.out 2>&1; status=$?
    check "a large request past the heap limit, in a cgroup" sh -c "test $status = 0 && printf '\"out of memory\"\n1000000\n' | cmp -s - oomlarge.out"
    # A string stream keeps a byte a character until a wide one comes:
    # 16 MB of text fits under a 128 MB heap limit (Bugs08 C13)
    cat > bigstream.dyl <<'EOF'
(define s (make <string-stream>))
(define chunk (make <string> size: 1000000 fill: #\a))
(dotimes (i 16) (display chunk stream: s))
(print (size (stream-contents s)))
EOF
    "$dylanc" -o bigstream bigstream.dyl >/dev/null 2>&1
    timeout 60 systemd-run --user --scope -q -p MemoryMax=512M -p MemorySwapMax=0 \
        ./bigstream > bigstream.out 2>&1; status=$?
    check "16 MB in a string stream, in a cgroup" sh -c "test $status = 0 && printf '16000000\n' | cmp -s - bigstream.out"
    # The Boehm collector's heap is full at the same limit, not killed by
    # the kernel first (Bugs08 C11)
    timeout 120 systemd-run --user --scope -q -p MemoryMax=1G -p MemorySwapMax=0 \
        ./oomsmallb > oomsmall.out 2>&1; status=$?
    check "--gc boehm a heap of small objects full, in a cgroup" sh -c "test $status = 1 && printf 'Dylan error: out of memory\n' | cmp -s - oomsmall.out"
    # The memory the MPS keeps after a collection is given back before
    # the process grows past twice the heap limit: a program whose live
    # data stays under the limit runs to its end, neither killed nor
    # stalled near the cgroup's limit (Bugs08 C12)
    cat > rebuild.dyl <<'EOF'
(define-method build (n) (for ((i 0 (+ i 1)) (l '() (cons i l))) ((= i n) (size l))))
(for ((k 0 (+ k 1))) ((= k 20)) (build 7500000))
(print 'done)
EOF
    "$dylanc" -o rebuild rebuild.dyl >/dev/null 2>&1
    timeout 60 systemd-run --user --scope -q -p MemoryMax=1G -p MemorySwapMax=0 \
        ./rebuild > rebuild.out 2>&1; status=$?
    check "garbage kept by the MPS, in a cgroup" sh -c "test $status = 0 && printf 'done\n' | cmp -s - rebuild.out"
fi
for o in -O0 -O1 -O3 -Os -g; do
    check "$o" "$dylanc" $o -o opt greet.dyl main.dyl
    check "$o runs" output_is "$expected" ./opt
done
check "--trampoline --cc clang" "$dylanc" --trampoline --cc clang -o tramp greet.dyl main.dyl
check "--trampoline runs" output_is "$expected" ./tramp
for c in gcc clang; do
    check "--lto --cc $c" "$dylanc" --lto --cc $c -o lto greet.dyl main.dyl
    check "--lto --cc $c runs" output_is "$expected" ./lto
    # Silent: GCC once warned of the atomic load of a function's entry
    check "--lto --cc $c, no warnings" sh -c '"$0" --lto --cc "$1" -o lto greet.dyl main.dyl > lto.out 2>&1 && ! grep -q warning lto.out' "$dylanc" $c
done
# Instances made on the stack: link-time optimization once dropped the
# stores that made them (C's aliasing rules).
cat > stack.dyl <<'EOF'
(define-class <pt> (<object>) (x init-keyword: x:))
(define-class <pt3> (<pt>) (z init-keyword: z:))
(define-method f () (if (instance? (make <pt3> x: 1 z: 3) <real>) 1 2))
(print (f))
(define-method g (n) (bind ((p (make <pt3> x: n z: 3))) (if (instance? p <pt>) (x p) 2)))
(print (g 5))
EOF
check "--lto, instances on the stack" "$dylanc" --lto -o ltostack stack.dyl
check "--lto, instances on the stack, run" output_is "2
5" ./ltostack
check "--whole" "$dylanc" --whole -o whole greet.dyl main.dyl
check "--whole runs" output_is "$expected" ./whole
check "the library's object kept" sh -c "ls '$here/../../runtime/build/library/'*.o"
check "CC" env CC=clang "$dylanc" -o withcc greet.dyl main.dyl
check "CC runs" output_is "$expected" ./withcc
check "modules" "$dylanc" -k -o mods module.dyl counting.dyl use.dyl app.dyl
check "modules run" output_is 5 ./mods
check "a file per module" test -f mods-counting.c -a -f mods-app.c
check "the library's C the same for two programs" \
      sh -c 'sed s/kept-dylan/X/ kept-dylan.c > k.txt; sed s/mods-dylan/X/ mods-dylan.c > m.txt; cmp k.txt m.txt'
check "a macro exported from its module" "$dylanc" -o macs macmods.dyl macdef.dyl macuse.dyl
check "the macro runs" output_is "$(printf 'hi\nhi\nhi')" ./macs
check "-E" sh -c "'$dylanc' -E macmods.dyl macdef.dyl macuse.dyl > expanded.txt"
check "-E writes the expansion" grep -q '=> (dotimes' expanded.txt
check "-E writes no C" test ! -e macmods.c
check "a run-time error" "$dylanc" -o fails fails.dyl
check "a run-time error's status" sh -c '! ./fails'
check "-g reports it too" "$dylanc" -g -o failsg fails.dyl
check "-g's status" sh -c '! ./failsg'
"$dylanc" bad.dyl >/dev/null 2>&1; status=$?
check "a compile error's status is 1" test "$status" = 1
check "nothing built" test ! -e bad
"$dylanc" -x greet.dyl >/dev/null 2>&1; status=$?
check "an unknown option's status is 2" test "$status" = 2
"$dylanc" >/dev/null 2>&1; status=$?
check "no files: status 2" test "$status" = 2
"$dylanc" nonesuch.dyl >/dev/null 2>&1; status=$?
check "a missing file: status 2" test "$status" = 2
check "-h" sh -c "'$dylanc' -h | grep -q Usage"
# -h and -E to a standard output that cannot be written: one line, not a
# Lisp backtrace (Bugs11 C11)
if [ -e /dev/full ]; then
    "$dylanc" -h > /dev/full 2> full.err; status=$?
    check "-h to a full device" sh -c "test $status = 1 && test \"\$(wc -l < full.err)\" = 1 && grep -q '^dylanc: cannot write the standard output: ' full.err"
    "$dylanc" -E macmods.dyl macdef.dyl macuse.dyl > /dev/full 2> full.err; status=$?
    check "-E to a full device" sh -c "test $status = 1 && test \"\$(wc -l < full.err)\" = 1 && grep -q '^dylanc: cannot write the standard output: ' full.err"
fi
# A NUL character in a variable's name is in the error that names the
# variable, as in bin/dylan (Bugs11 C10)
printf '(print (size (handler-case (pri\000nt 2) ((<error> condition: c) (format #f "~%sa" c)))))\n' '' > nulname.dyl
"$dylanc" -o nulname nulname.dyl >/dev/null 2>&1
check "a NUL in a variable's name" output_is '43' ./nulname
check "bin/dylan: a NUL in a variable's name" sh -c "'$dylan' nulname.dyl 2>/dev/null | grep -q '^43\$'"
# and in a name the runtime takes from a symbol as the program runs
printf '(define-generic-function f\000g (x))\n(define-method f\000g ((x <integer>)) x)\n(print (size (handler-case (f\000g "s") ((<error> condition: c) (format #f "~%sa" c)))))\n(f\000g 1.5)\n' '' > nulgeneric.dyl
"$dylanc" -o nulgeneric nulgeneric.dyl >/dev/null 2>&1
check "a NUL in a generic function's name" output_is '28' sh -c './nulgeneric 2>/dev/null'
check "that name in the report of an error" sh -c "./nulgeneric 2>&1 >/dev/null | od -c | grep -q 'f  *.0  *g'"
check "bin/dylan: a NUL in a generic function's name" sh -c "'$dylan' nulgeneric.dyl 2>/dev/null | grep -q '^28\$'"
# No file of the user's is replaced or deleted but the executable
cp main.dyl src
"$dylanc" src >/dev/null 2>&1; status=$?
check "an executable that would replace its source: status 2" test "$status" = 2
check "the source kept" cmp -s main.dyl src
"$dylanc" -o src greet.dyl src >/dev/null 2>&1; status=$?
check "-o naming a source: status 2" test "$status" = 2
check "that source kept" cmp -s main.dyl src
echo '(print 3)' > three.c
"$dylanc" -k three.c >/dev/null 2>&1; status=$?
check "-k C that would replace its source: status 2" test "$status" = 2
check "nothing written" test ! -e three.h -a ! -e three-dylan.c
check "a source named .c" output_is 3 sh -c "'$dylanc' three.c && ./three"
check "a source named .c kept" output_is '(print 3)' cat three.c
echo mine > other.c; echo mine > other.h; cp main.dyl other.dyl
check "other.c beside other.dyl" "$dylanc" greet.dyl other.dyl -o other
check "other.c and other.h kept" sh -c 'test "$(cat other.c other.h)" = "mine
mine"'
# A file name with characters Common Lisp takes for wildcards, and ??,
# which C takes for the start of a trigraph
cp main.dyl 'w??!*[1].dyl'
check "a name with * ? [" "$dylanc" -k greet.dyl 'w??!*[1].dyl' -o 'w??!*[1]'
check "it runs" output_is "$expected" './w??!*[1]'
"$dylanc" 'none??.dyl' >/dev/null 2>&1; status=$?
check "a missing file with ? in its name: status 2" test "$status" = 2
# A C compiler that is not there is reported, not a Lisp backtrace
"$dylanc" --cc no-such-cc -o nocc greet.dyl main.dyl >nocc.out 2>&1; status=$?
check "no C compiler: status 1" test "$status" = 1
check "no C compiler: reported plainly" sh -c '! grep -q Backtrace nocc.out && grep -q "the C compiler failed" nocc.out'
check "no C compiler: no C left" test ! -e nocc.c -a ! -e nocc.h
# CC and --cc may hold arguments after the program, which are split at
# blanks as the shell splits $CC; CC set but empty is CC unset (Bugs10 C14)
check "CC with arguments" env CC='gcc -O1' "$dylanc" -o ccargs greet.dyl main.dyl
check "CC with arguments: it runs" output_is "$expected" ./ccargs
check "--cc with arguments" "$dylanc" --cc 'gcc  -O1' -o ccargs2 greet.dyl main.dyl
check "--cc with arguments: it runs" output_is "$expected" ./ccargs2
check "CC empty" env CC= "$dylanc" -o ccempty greet.dyl main.dyl
check "CC empty: it runs" output_is "$expected" ./ccempty
"$dylanc" --cc '' greet.dyl main.dyl >ccblank.out 2>&1; status=$?
check "--cc empty: status 2" test "$status" = 2
# bin/dylan < file: an unhandled error ends the run, as it ends a
# compiled program, and break carries on
cat > batch.dyl <<'EOF'
(print 1)
(break "look ~a" 42)
(print 2)
(car 5)
(print 3)
EOF
"$dylan" < batch.dyl > batch.out 2> batch.err; status=$?
check "bin/dylan < file: an error's status is 1" test "$status" = 1
check "bin/dylan < file: stops at the error" sh -c 'grep -q "^2" batch.out && ! grep -q "^3" batch.out'
check "bin/dylan < file: the error reported" grep -q "^Dylan error: " batch.err
check "bin/dylan < file: break reported" grep -q "^Dylan break: look 42" batch.err
echo '(print 4)' | "$dylan" > batch.out 2>&1; status=$?
check "bin/dylan < file: status 0 without an error" test "$status" = 0
# bin/dylan writes the standard output and error in the order a compiled
# program does: the output so far first, and the error at once, though it
# end with no newline (Bugs10 L9)
cat > order.dyl <<'EOF'
(define-method main ()
  (format #t "a")
  (format *standard-error* "b~%")
  (format #t "c~%")
  (format *standard-error* "d")
  (format #t "e~%")
  (write 1 stream: *standard-error*)
  (print 2)
  (format *standard-error* "f~%"))
(main)
EOF
printf 'ab\nc\nde\n12\nf\n' > order.want
check "the standard output and error in order, compiled" sh -c "'$dylanc' order.dyl && ./order > order.c.out 2>&1 && cmp -s order.c.out order.want"
check "the standard output and error in order, bin/dylan" sh -c "'$dylan' < order.dyl > order.l.raw 2>&1 && grep -v -e '^Dylan version' -e '^Entering Dylan' -e '^Leave by typing' -e '^;' -e '^? *\$' -e '^\$' order.l.raw > order.l.out && cmp -s order.l.out order.want"
# A UTF-8 byte-order mark at the start of a file is skipped, before its
# header (Bugs10 B18)
printf '\357\273\277module: m\n\n(define-module m (use dylan))\n(format #t "bom ok~%%")\n' > bom.dyl
check "a byte-order mark, compiled" sh -c "'$dylanc' bom.dyl && test \"\$(./bom)\" = 'bom ok'"
check "a byte-order mark, bin/dylan file" sh -c "'$dylan' bom.dyl 2>&1 | grep -q '^bom ok' && ! '$dylan' bom.dyl 2>&1 | grep -q 'Dylan error'"
check "a byte-order mark, bin/dylan < file" sh -c "'$dylan' < bom.dyl 2>&1 | grep -q '^bom ok' && ! '$dylan' < bom.dyl 2>&1 | grep -q 'Dylan error'"
# Unhandled warnings from several threads are each reported on a line of
# its own (Bugs10 C10)
cat > warnings.dyl <<'EOF'
(define w (method (k) (dotimes (i 200) (signal "thread ~a warning ~a" k i))))
(define ts (map (method (k) (make-thread (method () (w k)))) '(0 1 2 3)))
(do join-thread ts)
EOF
check "warnings from threads, a line each" sh -c "'$dylanc' warnings.dyl && ./warnings 2> warnings.err && test \$(wc -l < warnings.err) = 800 && ! grep -qv '^Dylan warning: thread [0-3] warning [0-9]*\$' warnings.err"
# bin/dylan: the heap filling up is reported as "out of memory", and the
# run ends, as in a compiled program, within the memory its cgroup allows
# (where systemd-run can make one)
if systemd-run --user --scope -q true >/dev/null 2>&1; then
    cat > fill.dyl <<'EOF'
(define l '())
(print (handler-case (while #t (set! l (cons l l)))
         ((<error> condition: c) (format #f "caught: ~a" c))))
(print 'after)
EOF
    timeout 120 systemd-run --user --scope -q -p MemoryMax=512M -p MemorySwapMax=0 \
        "$dylan" < fill.dyl > fill.out 2> fill.err; status=$?
    check "bin/dylan: a heap of small objects full" sh -c "test $status = 1 && printf 'Dylan error: out of memory\n' | cmp -s - fill.err"
    check "bin/dylan: the run ends there" sh -c '! grep -q "caught\|after" fill.out'
    # Garbage is not taken for a full heap: everything is collected first
    cat > churn.dyl <<'EOF'
(define-method build (n) (for ((i 0 (+ i 1)) (l '() (cons i l))) ((= i n) (size l))))
(for ((k 0 (+ k 1))) ((= k 20)) (build 4000000))
(print 'done)
EOF
    timeout 120 systemd-run --user --scope -q -p MemoryMax=512M -p MemorySwapMax=0 \
        "$dylan" < churn.dyl > churn.out 2> churn.err; status=$?
    check "bin/dylan: garbage under the limit, in a cgroup" sh -c "test $status = 0 && grep -q '^done' churn.out && test ! -s churn.err"
    # No cgroup level sets a limit ("max"): the machine's memory decides,
    # not a limit of nothing (Bugs09 L1)
    timeout 120 systemd-run --user --scope -q \
        "$dylan" < churn.dyl > churn.out 2> churn.err; status=$?
    check "bin/dylan: garbage, in a cgroup with no limit" sh -c "test $status = 0 && grep -q '^done' churn.out && test ! -s churn.err"
    # A recursion too deep for the stack is the error a handler can catch,
    # though each level keeps a list: the stack used is at most a quarter
    # of the heap's limit, which is not reached first (Bugs09 L6)
    cat > deepapply.dyl <<'EOF'
(define-method h (n) (if (= n 0) 0 (+ 1 (apply h (list (- n 1))))))
(print (handler-case (h 100000000)
         ((<error> condition: c) (format #f "caught: ~a" c))))
(print 'after)
EOF
    timeout 300 systemd-run --user --scope -q -p MemoryMax=2G -p MemorySwapMax=0 \
        "$dylan" < deepapply.dyl > deepapply.out 2> deepapply.err; status=$?
    check "bin/dylan: a recursion through apply too deep, in a cgroup" sh -c "test $status = 0 && grep -q '^\"caught: the stack is exhausted\"' deepapply.out && grep -q '^after' deepapply.out && test ! -s deepapply.err"
fi
# bin/dylan under a limit on the address space: a heap and stack that fit
# it, as a compiled program's heap fits it; under 1152 MB, a plain refusal
# (Bugs09 L2, Bugs10 L1)
cat > small.dyl <<'EOF'
(print (size (make <vector> size: 1000)))
EOF
(ulimit -v 1500000; "$dylan" small.dyl > small.out 2> small.err); status=$?
check "bin/dylan: under a limit on the address space" sh -c "test $status = 0 && grep -q '^1000' small.out && test ! -s small.err"
(ulimit -v 900000; "$dylan" small.dyl > small.out 2> small.err); status=$?
check "bin/dylan: an address space too small refused" sh -c "test $status = 2 && grep -q '^dylan: the address space allowed (ulimit -v) is 878 MB' small.err"
(ulimit -v 1179648; "$dylan" small.dyl > small.out 2> small.err); status=$?
check "bin/dylan: under the smallest limit on the address space" sh -c "test $status = 0 && grep -q '^1000' small.out && test ! -s small.err"
(ulimit -v 1048576; "$dylan" small.dyl > small.out 2> small.err); status=$?
check "bin/dylan: 1024 MB of address space refused" sh -c "test $status = 2 && grep -q '^dylan: the address space allowed (ulimit -v) is 1024 MB' small.err"
# The image failing to start ends the run with a message, not in a
# debugger waiting on the standard input (Bugs10 L1)
(ulimit -v 1048576; sleep 5 | timeout -k 2 4 "$here/../../bin/dylan-image" \
     --dynamic-space-size 512MB --control-stack-size 128MB --end-runtime-options small.dyl \
     > small.out 2> small.err); status=$?
check "bin/dylan: an image that cannot start says so" sh -c "test $status = 1 && grep -q '^dylan: cannot start: ' small.err"
# A write to the standard output that fails ends the run with status 1 and
# a message, in both: a full device, at exit or in the middle of the run,
# and a closed output
cat > fullout.dyl <<'EOF'
(print 'hello)
EOF
cat > fullmid.dyl <<'EOF'
(define-method try (f) (handler-case (f) ((<error> condition: c) 'caught)))
(print (try (method () (for ((i 0 (+ i 1))) ((= i 200000) 'done) (print "a line of output to fill the buffer")))))
(format *standard-error* "still running~%")
EOF
"$dylanc" -o fullout fullout.dyl >/dev/null 2>&1
"$dylanc" -o fullmid fullmid.dyl >/dev/null 2>&1
for prog in fullout fullmid; do
    ./$prog > /dev/full 2> $prog.c.err; echo "rc=$?" >> $prog.c.err
    "$dylan" $prog.dyl > /dev/full 2> $prog.l.err; echo "rc=$?" >> $prog.l.err
    for impl in c l; do
        check "$prog, $impl: a full standard output" \
              grep -qx 'Dylan error: write: the standard output: No space left on device' $prog.$impl.err
        check "$prog, $impl: status 1 and no more" sh -c "tail -1 $prog.$impl.err | grep -qx rc=1 && [ \$(wc -l < $prog.$impl.err) = 2 ]"
    done
done
./fullout >&- 2> fullout.closed.err; echo "rc=$?" >> fullout.closed.err
check "a closed standard output" grep -qx 'Dylan error: write: the standard output: Bad file descriptor' fullout.closed.err
check "a closed standard output: status 1" grep -qx rc=1 fullout.closed.err
# The stream the transcript gives a print-object is closed once its value
# is printed: kept and written to later, it is a Dylan error
cat > keptstream.dyl <<'EOF'
(define saved #f)
(define-class <p> (<object>))
(define-method print-object ((o <p>) s e) (set! saved s) (write "x" stream: s))
(make <p>)
(print (handler-case (for ((i 0 (+ i 1))) ((= i 30000) 'wrote) (write "hello" stream: saved))
         ((<error> condition: c) (format #f "ERR: ~a" c))))
EOF
"$dylan" < keptstream.dyl > keptstream.out 2>&1
check "bin/dylan: a kept transcript stream is closed" grep -q 'ERR: write: the stream is closed' keptstream.out
# What the program wrote comes before a warning, as in a compiled program
cat > warn.dyl <<'EOF'
(begin (format #t "before ") (signal "w") (format #t "after~%"))
EOF
"$dylan" warn.dyl > batch.out 2>&1 < /dev/null
check "bin/dylan file: output flushed before a warning" grep -q "^before Dylan warning: w$" batch.out
# One value returned through values is not numbered
printf '(values 1)\n' | "$dylan" > batch.out 2>&1
check "bin/dylan: one value through values" sh -c 'grep -q "^;Value: 1$" batch.out && ! grep -q "^;Value\[1\]: 1$" batch.out'
# An error whose message cannot be printed: the error printing it causes
# is reported, as in a compiled program
cat > badprint.dyl <<'EOF'
(define-class <a> (<object>))
(define-method print-object ((a <a>) s e) (car 5))
(print 2)
(error "bad ~a" (make <a>))
(print 3)
EOF
"$dylan" badprint.dyl > batch.out 2> batch.err < /dev/null; status=$?
check "bin/dylan file: an unprintable error's status is 1" test "$status" = 1
check "bin/dylan file: an unprintable error stops the run" sh -c 'grep -q "^2" batch.out && ! grep -q "^3" batch.out'
check "bin/dylan file: the error printing it causes reported" grep -q "^Dylan error: not a list: 5" batch.err
# SIGTERM ends a run at once, twice over too (GNU timeout signals the
# process, then its group); KILL, 10 s later, would give 137
echo '(while #t 1)' > loop.dyl
timeout -k 10 2 "$dylan" loop.dyl > /dev/null 2>&1 < /dev/null; status=$?
check "bin/dylan file: SIGTERM ends it" test "$status" = 124
"$dylan" loop.dyl > /dev/null 2>&1 < /dev/null & pid=$!
sleep 2; kill -TERM $pid; wait $pid; status=$?
check "bin/dylan file: SIGTERM's status is 143" test "$status" = 143
# So it ends dylanc, in a macro that never returns, or while the C
# compiler runs, which it ends too; its temporary directory is removed
mkdir tmp
echo '(define-macro m () (while #t 1) 1) (print (m))' > macro-loop.dyl
TMPDIR="$work/tmp" timeout -k 10 2 "$dylanc" -o macro-loop macro-loop.dyl > /dev/null 2>&1; status=$?
check "SIGTERM ends dylanc" test "$status" = 124
check "SIGTERM: dylanc's temporary directory removed" sh -c '[ -z "$(ls tmp)" ]'
printf '#!/bin/sh\n[ "$1" = --version ] && exit 0\necho $$ > cc.pid\nexec sleep 60\n' > slowcc; chmod +x slowcc
echo '(print 1)' > one.dyl
TMPDIR="$work/tmp" "$dylanc" --cc "$work/slowcc" -o one one.dyl > /dev/null 2>&1 & pid=$!
while [ ! -s cc.pid ] && kill -0 $pid 2>/dev/null; do sleep 0.1; done
kill -TERM $pid; wait $pid; status=$?
check "SIGTERM in the C compiler: dylanc's status is 143" test "$status" = 143
sleep 0.5
check "SIGTERM in the C compiler: it is ended" sh -c '! kill -0 "$(cat cc.pid)"'
check "SIGTERM in the C compiler: the temporary directory removed" sh -c '[ -z "$(ls tmp)" ]'
printf '#!/bin/sh\nkill -9 $$\n' > killedcc; chmod +x killedcc
"$dylanc" --cc "$work/killedcc" -o one one.dyl > killed.out 2>&1; status=$?
check "a C compiler a signal ends: status 1" test "$status" = 1
check "a C compiler a signal ends: reported" grep -q "was ended by signal 9" killed.out
# A header in a file with CRLF line ends
printf 'module: dylan-user\r\nauthor: me \r\n \r\n(define x\r\n  3)\r\n(print x)\r\n' > crlf.dyl
"$dylan" crlf.dyl > batch.out 2>&1 < /dev/null
check "bin/dylan file: CRLF header" grep -q "^3" batch.out
printf 'author: me\r\n\r\n(print 2)\r\n' > crlf2.dyl
"$dylan" crlf2.dyl > batch.out 2>&1 < /dev/null
check "bin/dylan file: CRLF header without module:" grep -q "^2" batch.out
# bin/dylan FILE reads the file as it reads the standard input
"$dylan" batch.dyl > batch.out 2> batch.err < /dev/null; status=$?
check "bin/dylan file: an error's status is 1" test "$status" = 1
check "bin/dylan file: stops at the error" sh -c 'grep -q "^2" batch.out && ! grep -q "^3" batch.out'
check "bin/dylan file: the error reported" grep -q "^Dylan error: " batch.err
echo '(print 4)' > four.dyl
check "bin/dylan file: status 0 without an error" sh -c '"$0" four.dyl < /dev/null | grep -q "^4"' "$dylan"
# bin/dylan reads a file's header, from the file or the standard input,
# and compiles the forms in the module it names
printf 'module: dylan-user\nauthor: me\n        Example, Inc.\n\n(print (+ 1 2))\n' > header.dyl
check "bin/dylan file: a header read" sh -c '"$0" header.dyl < /dev/null 2>&1 | grep -q "^3" && ! "$0" header.dyl < /dev/null 2>&1 | grep -q error' "$dylan"
check "bin/dylan < file: a header read" sh -c '"$0" < header.dyl 2>&1 | grep -q "^3" && ! "$0" < header.dyl 2>&1 | grep -q error' "$dylan"
printf 'module: nosuch\n\n(print 1)\n' > nosuch.dyl
"$dylan" < nosuch.dyl > nosuch.out 2> nosuch.err; status=$?
check "bin/dylan < file: a header's unknown module" sh -c 'test "$0" = 1 && grep -q "^Dylan error: unknown module nosuch" nosuch.err && ! grep -q "^1" nosuch.out' "$status"
printf 'list (print 5)\n' > noheader.dyl
check "bin/dylan < file: a first line not a header is read" sh -c '"$0" < noheader.dyl 2>&1 | grep -q "^5"' "$dylan"
# Writing to a closed pipe ends the run, as SIGPIPE ends a compiled
# program; an output that fails otherwise is an error reported
echo '(for ((i 0 (+ i 1))) ((= i 200000)) (print i))' > pipe.dyl
(timeout -s KILL 60 "$dylan" pipe.dyl < /dev/null; echo $? > pipe.status) | head -1 > /dev/null
check "bin/dylan: a closed pipe ends the run" test "$(cat pipe.status)" = 141
timeout -s KILL 60 "$dylan" pipe.dyl < /dev/null >&- 2> closed.err; status=$?
check "bin/dylan: a closed standard output is an error" sh -c 'test "$0" = 1 && grep -q "^Dylan error: " closed.err' "$status"
"$dylan" no-such-file.dyl > usage.out 2> usage.err < /dev/null; status=$?
check "bin/dylan: a file it cannot read" sh -c 'test "$0" = 2 && grep -q "^dylan: cannot read no-such-file.dyl" usage.err && grep -q "^usage: dylan" usage.err' "$status"
"$dylan" four.dyl four.dyl > usage.out 2> usage.err < /dev/null; status=$?
check "bin/dylan: two arguments refused" sh -c 'test "$0" = 2 && grep -q "^usage: dylan" usage.err' "$status"
# A file's name is the system's: a *, ?, [ or \ in it is no wildcard nor
# escape.  A file it may not open is one it cannot read; a byte that is not
# UTF-8 is read as U+FFFD, as from the standard input.
echo '(print 6)' > 'odd*[1]?.dyl'
check "bin/dylan: a file named with * [ ?" sh -c '"$0" "$1" < /dev/null 2>&1 | grep -q "^6"' "$dylan" 'odd*[1]?.dyl'
echo '(print 7)' > 'back\slash.dyl'
check "bin/dylan: a file named with \\" sh -c '"$0" "$1" < /dev/null 2>&1 | grep -q "^7"' "$dylan" 'back\slash.dyl'
if [ "$(id -u)" != 0 ]; then
    echo '(print 8)' > unreadable.dyl
    chmod 000 unreadable.dyl
    "$dylan" unreadable.dyl > usage.out 2> usage.err < /dev/null; status=$?
    check "bin/dylan: a file it may not read" sh -c 'test "$0" = 2 && grep -q "^dylan: cannot read unreadable.dyl" usage.err' "$status"
    chmod 644 unreadable.dyl
fi
printf '(print (size "a\377b"))\n' > latin.dyl
check "bin/dylan: a byte not UTF-8 read as U+FFFD" sh -c '"$0" latin.dyl < /dev/null 2>&1 | grep -q "^3"' "$dylan"
# The transcript writes no more of a value than 100,000 characters: a
# circular one ends
printf '(define x (list 1 2))\n(set! (cdr (cdr x)) x)\n(print (quote after))\n' > circular.dyl
timeout -s KILL 60 "$dylan" circular.dyl < /dev/null > circular.out 2>&1
check "bin/dylan: a circular value's transcript ends" sh -c 'grep -q "^;Value: (1 2 1 2 .* \.\.\.$" circular.out && grep -q "^after" circular.out'
# A value whose print-object signals, or recurs without end, is not
# printed, and the run goes on, as in a compiled program, which has no
# transcript (Bugs07 L6)
cat > unprintable.dyl <<'EOF'
(define-class <person> (<object>) (name))
(define-method print-object ((p <person>) (s <stream>) e) (format s "{person ~a}" (name p)))
(define q (make <person>))
(set! q q)
(define-class <deep> (<object>))
(define-method print-object ((p <deep>) (s <stream>) e) (print-object p s e) 1)
(make <deep>)
(print 'after)
EOF
timeout -s KILL 120 "$dylan" unprintable.dyl < /dev/null > unprintable.out 2>&1; status=$?
check "bin/dylan: a value print-object cannot print" sh -c 'test "$0" = 0 && grep -q "^;Value: {the value could not be printed: the slot name is not initialized}$" unprintable.out && grep -q "^;Value: {the value could not be printed: the stack is exhausted}$" unprintable.out && grep -q "^after" unprintable.out' "$status"
# Read from a file, a program has no read-eval-print loop's restart:
# abort ends it as an unhandled error, and it sees no handlers of its own
cat > abort.dyl <<'EOF'
(define hs '())
(do-handlers (method (type test function description) (set! hs (cons type hs))))
(print hs)
(abort)
(print 5)
EOF
"$dylan" < abort.dyl > abort.out 2> abort.err; status=$?
check "bin/dylan < file: abort's status is 1" test "$status" = 1
check "bin/dylan < file: abort ends the run, with no handlers" sh -c 'grep -q "^()" abort.out && ! grep -q "^5" abort.out'
check "bin/dylan < file: abort reported" grep -q "^Dylan error: no handler was established for the restart" abort.err
# The C compiler's warnings about a constant vector the library's bounds
# checks guard are not shown
echo '(print (third #(1 2) default: 5))' > bounds.dyl
check "no C warning for a guarded constant vector" sh -c '"$0" -o bounds bounds.dyl > bounds.out 2>&1 && ! grep -q warning bounds.out && [ "$(./bounds)" = 5 ]' "$dylanc"
# Nor about a store into the car of (), which the library's test rules out
printf "(print (set! (car '()) 1))\n" > setcar.dyl
check "no C warning for (set! (car '()) 1)" sh -c '"$0" -o setcar setcar.dyl > setcar.out 2>&1 && ! grep -q warning setcar.out && ./setcar 2>&1 | grep -q "not a pair: ()"' "$dylanc"
# An unhandled warning is reported as a compiled program reports it
echo '(signal "low ~a" 1)' | "$dylan" > warn.out 2> warn.err
check "bin/dylan: an unhandled warning" grep -q "^Dylan warning: low 1$" warn.err
# A program may change a literal; the host compiler's warning about it is
# not part of the output
echo '(print (bind ((s "cab")) (set! (element s 0) #\z) s))' | "$dylan" > literal.out 2>&1
check "bin/dylan: changing a literal is quiet" sh -c '! grep -qi warning literal.out && grep -q "zab" literal.out'
# (exit) is the loop's command to quit, unless the program defines exit
printf "(print 'one)\n(exit)\n(print 'two)\n" | "$dylan" > exit.out 2>&1
check "bin/dylan: (exit) quits" sh -c 'grep -q "^one" exit.out && ! grep -q "^two" exit.out'
printf "(define-method exit () (print 'mine))\n(exit)\n(print 'two)\n" | "$dylan" > exit.out 2>&1
check "bin/dylan: (exit) calls a program's exit" sh -c 'grep -q "^mine" exit.out && grep -q "^two" exit.out'
# A module defined again may not come to import a name under which a
# module using it defined a variable of its own (chapter 5)
cat > redefine.dyl <<'EOF2'
(define-module m1 (use dylan) (export f))
(dylan:in-module m1)
(define-method f () 'm1-f)
(define-method g () 'm1-g)
(dylan:in-module dylan-user)
(define-module client (use dylan) (use m1))
(dylan:in-module client)
(define g 'client-g)
(dylan:in-module dylan-user)
(define-module m1 (use dylan) (export f g))
EOF2
"$dylan" < redefine.dyl > redefine.out 2> redefine.err
check "bin/dylan: a module redefined over a user's own variable" grep -q "^Dylan error: define-module: client defines g, which it would import from module m1" redefine.err
# At a terminal (a pseudo-terminal python3 drives): each line is sent once
# the output has paused
if command -v python3 > /dev/null; then
    cat > tty.py <<'EOF2'
import os, pty, select, sys, time
pid, fd = pty.fork()
if pid == 0:
    os.execv(sys.argv[1], sys.argv[1:2])
out = b""
def drain():
    global out
    quiet, end = time.time() + 1.5, time.time() + 60
    while time.time() < min(quiet, end):
        if select.select([fd], [], [], 0.1)[0]:
            try:
                data = os.read(fd, 4096)
            except OSError:
                return
            if not data:
                return
            out += data
            quiet = time.time() + 1.5
drain()
for line in sys.stdin.read().split("\n")[:-1]:
    os.write(fd, line.replace("^D", "\x04").encode() + (b"" if line == "^D" else b"\n"))
    drain()
os.kill(pid, 9)
sys.stdout.write(out.decode("utf-8", "replace"))
EOF2
    # Ctrl-D inside a form: the error at once, and the next line kept
    printf '(+ 1\n^D\n(+ 3 4)\n' | python3 -I tty.py "$dylan" > eof.out 2>&1
    check "bin/dylan at a terminal: Ctrl-D in a form reported at once" sh -c 'sed -n "/End of file inside a Dylan list/,\$p" eof.out | grep -q "^7"'
    # The debugger offers the restarts that apply, described, made with
    # restart-query, and a return the condition's protocol allows
    cat > menu.in <<'EOF2'
(handler-bind (<simple-restart> (method (c n) 1) test: (method (r) #f) description: "never") (error "e1"))
0
(handler-case (error "e2") ((<simple-restart> description: (method (s) (format s "by function"))) 'chosen))
0
(define-class <use-value> (<restart>) (v init-value: 0))
(define-method restart-query ((r <use-value>)) (set! (v r) 42))
(handler-case (error "e3") ((<use-value> condition: r description: "use a value") (v r)))
0
(define-class <rw> (<serious-condition>))
(define-method return-allowed? ((c <rw>)) #t)
(define-method return-query ((c <rw>)) 99)
(list (signal (make <rw>)) 'back)
1
EOF2
    python3 -I tty.py "$dylan" < menu.in > menu.out 2>&1
    check "the debugger: a restart whose test fails not offered" sh -c 'grep -q "Error: e1" menu.out && ! grep -q "\] never" menu.out'
    check "the debugger: a description function" sh -c 'grep -q "0: \[DYLAN-RESTART\] by function" menu.out && grep -q "^;Value: chosen" menu.out'
    check "the debugger: restart-query" grep -q "^;Value: 42" menu.out
    check "the debugger: return when the protocol allows it" sh -c 'grep -q "DYLAN-RETURN *\] Return from the signal" menu.out && grep -q "^;Value: (99 back)" menu.out'
fi
# A # that ends the standard input, after a form, is an end of file there
# as at the end of a file
printf '(print 1)\n#' | "$dylan" > hash-end.out 2>&1
check "bin/dylan: a # ending the standard input" grep -q "End of file after # in Dylan input" hash-end.out
# bin/dylan recurses as deep as a compiled program: a million calls
printf '(define-method count-up (n) (if (= n 0) 0 (+ 1 (count-up (- n 1)))))\n(print (count-up 1000000))\n' | "$dylan" > deep.out 2>&1; status=$?
check "bin/dylan: a recursion a million calls deep" sh -c "test $status = 0 && grep -q 1000000 deep.out"
# A recursion too deep is an error; one in its handler too is reported,
# and ends the run, in both
cat > deeper.dyl <<'EOF2'
(define-method count-up (n) (if (= n 0) 0 (+ 1 (count-up (- n 1)))))
(print 'before)
(handler-bind (<error> (method (c next) (count-up 100000000))) (count-up 100000000))
(print 'after)
EOF2
"$dylanc" -o deeper deeper.dyl >/dev/null 2>&1; ./deeper > deeper.out 2> deeper.err; status=$?
check "the stack exhausted in a handler: status 1" test "$status" = 1
check "the stack exhausted in a handler: reported" sh -c 'grep -q "^before" deeper.out && ! grep -q after deeper.out && grep -q "^Dylan error: the stack is exhausted" deeper.err'
# With no limit on the stack, a runaway recursion is still the error, in
# a stack of 1 GB, not one as large as memory (where it can be raised)
cat > down.dyl <<'EOF2'
(define-method down (n) (if (< n 0) 0 (+ 1 (down (+ n 1)))))
(print (handler-case (down 0) ((<error> condition: c) (format #f "ERR: ~a" c))))
(print 'after)
EOF2
"$dylanc" -o down down.dyl >/dev/null 2>&1
if (ulimit -s unlimited) 2>/dev/null; then
    (ulimit -s unlimited; ulimit -v 3145728; ./down) > down.out 2>&1; status=$?
    check "the stack exhausted with no stack limit" sh -c "test $status = 0 && grep -q 'ERR: the stack is exhausted' down.out && grep -q '^after' down.out"
fi
# Such a recursion keeping an object at each level, which the stack pins:
# with a few hundred megabytes of them, the MPS collected everything at
# almost every megabyte allocated, for a minute (Bugs08 C23)
cat > pinned.dyl <<'EOF2'
(define-method deep (n) (handler-case (+ 1 (deep (+ n 1))) ((<type-error>) 0)))
(print (handler-case (deep 0) ((<error> condition: c) (format #f "ERR: ~a" c))))
EOF2
"$dylanc" -o pinned pinned.dyl >/dev/null 2>&1
if (ulimit -s unlimited) 2>/dev/null; then
    (ulimit -s unlimited; ulimit -v 3145728; timeout 30 ./pinned) > pinned.out 2>&1; status=$?
    check "a deep recursion pinning objects, in time" sh -c "test $status = 0 && grep -q 'ERR: the stack is exhausted' pinned.out"
fi
# Thousands of threads alive at once start and end in time, as with the
# Boehm collector: under a second, where they took minutes (Bugs08 C24).
# The MPS read the process's CPU time, summed over its threads, at each
# refill of an allocation point; each thread took a megabyte of the
# nursery; and each new root was checked against all the others.
cat > threads.dyl <<'EOF2'
(define l (make <lock>))
(define count (make <atomic-integer>))
(acquire-lock l)
(define ts '())
(dotimes (i 16000)
  (set! ts (cons (make-thread (method () (with-lock (l) (atomic-add! count 1)))) ts)))
(release-lock l)
(for-each ((t ts)) () (join-thread t))
(print (atomic-value count))
EOF2
"$dylanc" -o threads threads.dyl >/dev/null 2>&1
if [ "$(ulimit -u)" = unlimited ] || [ "$(ulimit -u)" -ge 40000 ]; then
    (ulimit -s 1024; timeout 30 ./threads) > threads.out 2>&1; status=$?
    check "16000 threads alive at once, in time" sh -c "test $status = 0 && printf '16000\n' | cmp -s - threads.out"
fi
# A caught "out of memory" while a symbol is made leaves the table of
# symbols usable: in an address space with no room for a second copy of
# the name, the next symbol is made (Bugs07 C5).  The heap holds more
# than a quarter of the address space, which is full (C3) once it is
# collected, so the check of that is turned off.
cat > intern.dyl <<'EOF2'
(define s (make <byte-string> size: 300000000 fill: #\a))
(print (handler-case (as <symbol> s) ((<error> condition: c) (format #f "~a" c))))
(print (as <symbol> "hello"))
EOF2
"$dylanc" -o intern intern.dyl >/dev/null 2>&1
(ulimit -v 1000000; DYLAN_MPS_HEAP_LIMIT=0 timeout 60 ./intern) > intern.out 2>&1
check "out of memory while a symbol is made" sh -c "printf '\"out of memory\"\nhello\n' | cmp -s - intern.out"
# And while the table of the slots of built-in objects grows: the next
# such slot is read, not waited for (Bugs11 C2)
cat > nativeslot.dyl <<'EOF2'
(define-slot <object> tag init-value: 0)
(print (handler-case
         (begin (dotimes (i 100000000) (set! (tag i) i)) 'filled)
         ((<error> condition: c) (format #f "~a" c))))
(print (tag 5))
EOF2
"$dylanc" -o nativeslot nativeslot.dyl >/dev/null 2>&1
(DYLAN_MPS_HEAP_LIMIT=50000000 timeout 60 ./nativeslot) > nativeslot.out 2>&1
check "out of memory while the table of built-in objects' slots grows" sh -c "printf '\"out of memory\"\n5\n' | cmp -s - nativeslot.out"
# With Boehm's collector, while the table of symbols itself grows: a
# symbol is found afterwards, not waited for (Bugs11 C3)
cat > symtable.dyl <<'EOF2'
(print (handler-case
         (begin (dotimes (i 100000000) (as <symbol> (format #f "s~d" i))) 'filled)
         ((<error> condition: c) (format #f "~a" c))))
(print (as <symbol> "s5"))
EOF2
"$dylanc" --gc boehm -o symtable symtable.dyl >/dev/null 2>&1
(GC_MAXIMUM_HEAP_SIZE=40000000 timeout 60 ./symtable) > symtable.out 2>&1
check "--gc boehm out of memory while the table of symbols grows" sh -c "printf '\"out of memory\"\ns5\n' | cmp -s - symtable.out"
# And while the list of a class's instances made before a define-slot
# of it grows, which is under a lock: the program ends, as with the MPS
# (Bugs11 C4)
cat > earlylist.dyl <<'EOF2'
(define-class <c> (<object>) (a init-value: 1))
(define keep '())
(print (handler-case
         (begin (dotimes (i 100000000) (set! keep (cons (make <c>) keep))) 'filled)
         ((<error> condition: c) (format #f "~a" c))))
(print (a (make <c>)))
(define-slot <c> b init-value: 2)
EOF2
"$dylanc" --gc boehm -o earlylist earlylist.dyl >/dev/null 2>&1
(GC_MAXIMUM_HEAP_SIZE=20000000 timeout 60 ./earlylist) > earlylist.out 2>&1; status=$?
check "--gc boehm out of memory while a list of early instances grows" sh -c "test $status = 1 && printf 'Dylan error: out of memory\n' | cmp -s - earlylist.out"
"$dylan" < deeper.dyl > deeper.out 2> deeper.err; status=$?
check "bin/dylan: the stack exhausted in a handler: status 1" test "$status" = 1
check "bin/dylan: the stack exhausted in a handler: reported" sh -c 'grep -q "^before" deeper.out && ! grep -q after deeper.out && grep -q "^Dylan error: the stack is exhausted" deeper.err'
# An unhandled condition, a warning and a break are reported as display
# prints them, through the program's print-object, in both
cat > report.dyl <<'EOF2'
(define-class <pt> (<object>) (x init-keyword: x:))
(define-method print-object ((p <pt>) stream escape?) (format stream "{pt ~a}" (x p)))
(define-class <oops> (<error>))
(define-method print-object ((c <oops>) stream escape?) (format stream "OOPS ~a" (make <pt> x: 1)))
(signal "warn ~a" (make <pt> x: 2))
(break "brk ~s" (make <pt> x: 3))
(error (make <oops>))
EOF2
printf 'Dylan warning: warn {pt 2}\nDylan break: brk {pt 3}\nDylan error: OOPS {pt 1}\n' > report.want
"$dylanc" -o report report.dyl >/dev/null 2>&1; ./report > report.out 2> report.err; status=$?
check "a report through print-object" sh -c "test $status = 1 && cmp -s report.err report.want"
"$dylan" < report.dyl > report.out 2> report.err; status=$?
check "bin/dylan: a report through print-object" sh -c "test $status = 1 && cmp -s report.err report.want"
# A define of a variable that already has a value warns (chapter 4), in
# both: another define of it ran, or this one ran before
cat > redefine.dyl <<'EOF2'
(define foo 10)
(define foo 20)
(define (setter baz) 1)
(define (setter baz) 2)
(define-method f (n) (define qq n) qq)
(f 1)
(f 2)
(define-method g () (define once 1) once)
(g)
(print (list foo (setter baz) qq once))
EOF2
printf 'Dylan warning: redefining variable foo\nDylan warning: redefining variable (setter baz)\nDylan warning: redefining variable qq\n' > redefine.want
"$dylanc" -o redefine redefine.dyl >/dev/null 2>&1; ./redefine > redefine.out 2> redefine.err; status=$?
check "a second define warns" sh -c "test $status = 0 && cmp -s redefine.err redefine.want && grep -q '^(20 2 2 1)' redefine.out"
"$dylan" < redefine.dyl > redefine.out 2> redefine.err; status=$?
check "bin/dylan: a second define warns" sh -c "test $status = 0 && cmp -s redefine.err redefine.want && grep -q '^(20 2 2 1)' redefine.out"
# dylan:empty-environment! forgets what the loop defined, so that each
# name can be defined again: classes, generic functions and macros too
echo "(load \"$here/../../src/load-dylan.lisp\")" > empty.lisp
cat >> empty.lisp <<'EOF'
(in-package :dylan)
(defun run (text) (with-input-from-string (*standard-input* text) (rep)))
(run "(define-class <foo> (<object>)) (define-macro twice (x) `(begin ,x ,x)) (define-generic-function gg (x))")
(empty-environment!)
(run "(define <foo> 3) (define twice 4) (define gg 5) (print (list <foo> twice gg))")
EOF
check "dylan:empty-environment!" sh -c 'sbcl --script empty.lisp 2>&1 | grep -q "^(3 4 5)"'

# Modules whose names differ only in characters a file name cannot hold,
# and one whose name ends in -dylan, each have a C file of their own
cat > mdefs.dyl <<'EOF2'
(define-module a/b (use dylan) (export f))
(define-module a*b (use dylan) (export g))
(define-module my-dylan (use dylan) (export h))
(define-module main (use dylan) (use a/b) (use a*b) (use my-dylan))
EOF2
printf 'module: a/b\n\n(define-method f () 1)\n' > m1.dyl
printf 'module: a*b\n\n(define-method g () 2)\n' > m2.dyl
printf 'module: my-dylan\n\n(define-method h () 3)\n' > m3.dyl
printf 'module: main\n\n(print (list (f) (g) (h)))\n' > m4.dyl
check "modules a/b, a*b and my-dylan" sh -c "'$dylanc' -k -o mods2 mdefs.dyl m1.dyl m2.dyl m3.dyl m4.dyl && test \"\$(./mods2)\" = '(1 2 3)' && test -f mods2-a_2f_b.c -a -f mods2-a_2a_b.c -a -f mods2-my-dylan.c"
# Inputs and outputs that cannot be read or written are reported, not
# Lisp backtraces
mkdir adir
check "a directory as the input" sh -c "'$dylanc' -o x adir 2>&1 | grep -q 'adir is a directory'"
printf '(print (size "a\377b"))\n' > badutf.dyl
check "a byte that is not UTF-8 is read as U+FFFD" sh -c "'$dylanc' badutf.dyl && test \"\$(./badutf)\" = 3"
check "an output directory that is missing" sh -c "'$dylanc' -k -o nodir/sub/p badutf.dyl 2>&1 | grep -q '^dylanc: cannot write'"
check "an output directory that is missing, without -k" sh -c "'$dylanc' -o nodir/p badutf.dyl > nodir.out 2>&1; test \$? = 2 && grep -q '^dylanc: cannot write nodir/p: there is no directory' nodir.out"
# An output that is a directory, in a directory that cannot be written, or
# under a file, is reported before the program is compiled (Bugs10 C13)
mkdir -p outdir rodir && chmod 555 rodir
check "an output that is a directory" sh -c "'$dylanc' -o outdir badutf.dyl > outdir.out 2>&1; test \$? = 2 && grep -q '^dylanc: cannot write outdir: it is a directory' outdir.out"
check "an output directory that cannot be written" sh -c "test -w rodir || { '$dylanc' -o rodir/p badutf.dyl > rodir.out 2>&1; test \$? = 2 && grep -q '^dylanc: cannot write rodir/p: the directory rodir cannot be written' rodir.out; }"
check "an output directory that is a file" sh -c "'$dylanc' -o badutf.dyl/p badutf.dyl > notdir.out 2>&1; test \$? = 2 && grep -q '^dylanc: cannot write badutf.dyl/p: badutf.dyl is not a directory' notdir.out"
chmod 755 rodir
# define of a macro imported from another module: the macro is named, as
# the interactive implementation names it (Bugs10 B17)
printf 'module: dylan-user\n\n(define-module ma (use dylan) (export m))\n(define-module mb (use dylan) (use ma))\n' > mmods.dyl
printf 'module: ma\n\n(define-macro m (x) `(list ,x))\n' > mma.dyl
printf 'module: mb\n\n(define m 3)\n' > mmb.dyl
check "define of an imported macro" sh -c "'$dylanc' -o mm mmods.dyl mma.dyl mmb.dyl 2>&1 | grep -q 'error: define of m: m is a macro'"
# What a macro body writes goes to dylanc's standard error, as what
# define-for-macros writes does, not into the -E listing (Bugs10 C12)
printf '(define-for-macros (format #t "from define-for-macros~%%"))\n(define-macro mo () (format #t "from a macro body~%%") 1)\n(print (mo))\n' > mout.dyl
check "a macro body's output on the standard error" sh -c "'$dylanc' -E -o mout mout.dyl > mout.out 2> mout.err && ! grep -q 'from a' mout.out && grep -q 'from a macro body' mout.err && grep -q 'from define-for-macros' mout.err"
# One testing build at a time: a second, different one is refused
check "--gc-stress with --sanitize refused" sh -c "'$dylanc' --gc-stress --sanitize address -o two badutf.dyl > two.out 2>&1; test \$? = 2 && grep -q 'cannot be combined' two.out && test ! -e two"
check "two --sanitize kinds refused" sh -c "'$dylanc' --sanitize address --sanitize thread -o two badutf.dyl > two.out 2>&1; test \$? = 2 && grep -q 'cannot be combined' two.out"
printf "(print 'ok)\n" > 'q"x.dyl'
printf 'x' > q
check "a \" in the file's name" sh -c "'$dylanc' 'q\"x.dyl' && test \"\$(./'q\"x')\" = ok"
# UTF-8 cannot encode a surrogate: both write U+FFFD for one
printf '(write-line (as <unicode-string> (list (as <character> #xD800) #\\a)))\n' > surr.dyl
check "a surrogate is written as U+FFFD" sh -c "'$dylanc' surr.dyl && ./surr > surr.c.out && '$dylan' < surr.dyl > surr.l.out 2>&1 && printf '\"\\357\\277\\275a\"\\n' > surr.want && cmp -s surr.c.out surr.want && grep -q \"\$(cat surr.want)\" surr.l.out"
# The options a program is compiled with do not change the methods it
# finds by reflection
printf '(print (size (generic-function-methods size)))\n' > methods.dyl
"$dylanc" -o methods methods.dyl >/dev/null 2>&1 && ./methods > methods1.out
"$dylanc" --whole -o methods methods.dyl >/dev/null 2>&1 && ./methods > methods2.out
"$dylanc" -Os -o methods methods.dyl >/dev/null 2>&1 && ./methods > methods3.out
check "--whole and -Os keep the methods reflection finds" sh -c 'test -s methods1.out && cmp -s methods1.out methods2.out && cmp -s methods1.out methods3.out'
# Uses of macros nested in arguments, however deep, are not a macro that
# never stops; one whose expansion grows forever is, in both (Bugs08 C20)
printf '(define-macro count-down (n) (if (= n 0) 0 `(+ 1 (count-down ,(- n 1)))))\n(print (count-down 5000))\n' > deepmacro.dyl
check "macro uses nested 5000 deep" sh -c "'$dylanc' deepmacro.dyl && test \"\$(./deepmacro)\" = 5000"
printf '(define-macro grow (x) `(+ 1 (grow ,x)))\n(print (grow 1))\n' > grow.dyl
check "a macro whose expansion grows forever" sh -c "! '$dylanc' grow.dyl > grow.err 2>&1 && grep -q 'macros expanded 100000 times in one form -- one never stops?' grow.err && '$dylan' < grow.dyl 2>&1 | grep -q 'macros expanded 100000 times in one form -- one never stops?'"

echo "$checks checks, $failures failures"
[ "$failures" = 0 ]
