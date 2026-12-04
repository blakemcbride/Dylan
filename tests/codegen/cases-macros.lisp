;;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;;
;;;; Test programs for a program's own macros (CompilerPlan.md, milestone
;;;; M11: an extension), in the form of cases.lisp: define-macro,
;;;; define-for-macros and gensym (compiler/front/macros.lisp).

(
 ;; A macro's body builds its expansion, usually with backquote; #rest
 ;; collects the rest of the call.
 (macro-basics
  "(define-macro my-unless (test #rest body)
     `(if ,test #f (begin ,@body)))
   (define-macro twice (form) `(begin ,form ,form))
   (my-unless (= 1 2) (print 'one) (print 'two))
   (print (my-unless #t 'never))
   (define n 0)
   (twice (set! n (+ n 1)))
   (print n)"
  "one
two
#f
2
")

 ;; gensym makes names the program cannot write, so an expansion's own
 ;; variables capture nothing; the expansion's other names mean what they
 ;; mean where the macro is used.
 (macro-gensym
  "(define-macro swap! (a b)
     (bind ((tmp (gensym \"tmp\")))
       `(bind ((,tmp ,a)) (set! ,a ,b) (set! ,b ,tmp))))
   (define tmp 1)
   (define other 2)
   (swap! tmp other)
   (print (list tmp other))
   (bind ((x 'a) (y 'b))
     (swap! x y)
     (print (list x y)))"
  "(2 1)
(b a)
")

 ;; Macros may expand into uses of macros, themselves included, and into
 ;; definitions at top level.
 (macro-recursion-and-definitions
  "(define-macro my-or (#rest forms)
     (if (empty? forms)
         #f
         (bind ((v (gensym)))
           `(bind ((,v ,(first forms))) (if ,v ,v (my-or ,@(cdr forms)))))))
   (print (list (my-or) (my-or #f) (my-or #f 2 3)))
   (define-macro define-constant-getter (name value)
     `(define ,name (method () ,value)))
   (define-constant-getter answer 42)
   (define-macro define-both (a b)
     `(begin (define ,a 1) (define ,b 2)))
   (define-both first-one second-one)
   (print (list (answer) first-one second-one))"
  "(#f #f 2)
(42 1 2)
")

 ;; define-for-macros defines what macros' bodies call, while compiling
 ;; only; a macro's parameters are a method's.
 (macro-helpers
  "(define-for-macros
     (define zero-bindings (method (names) (map (method (n) (list n 0)) names)))
     (define *expansions* 0))
   (define-macro with-zeros (names #rest body)
     (set! *expansions* (+ *expansions* 1))
     `(bind ,(zero-bindings names) ,@body))
   (define-macro expansions () *expansions*)
   (print (with-zeros (a b) (list a b)))
   (print (with-zeros (c) c))
   (print (expansions))
   (define-macro keyed (#key (scale 1) value) (* scale value))
   (print (list (keyed value: 5) (keyed scale: 3 value: 5)))"
  "(0 0)
0
2
(5 15)
")

 ;; A local variable of a macro's name hides it.
 (macro-shadowed
  "(define-macro double (x) `(* 2 ,x))
   (print (double 4))
   (define apply-it (method (double) (double 4)))
   (print (apply-it (method (n) (+ n 100))))"
  "8
104
")

 (macro-error-in-body
  "(define-macro m (a) (error \"no good: ~s\" a))
   (m 1)"
  ""
  :compile-error "macro m: no good: 1")

 (macro-wrong-arguments
  "(define-macro m (a) a)
   (m 1 2)"
  ""
  :compile-error "macro m: wrong number of arguments")

 (macro-as-variable
  "(define-macro m (a) a)
   (print m)"
  ""
  :compile-error "m is a macro")

 (macro-not-top-level
  "(define f (method () (define-macro m () 1)))"
  ""
  :compile-error "define-macro must be at top level")

 ;; define-module and define-for-macros are defining forms too (chapters
 ;; 12 and 16).
 (module-not-top-level
  "(define f (method (x) (define-module zz (use dylan)) x))"
  ""
  :compile-error "define-module must be at top level")

 (define-for-macros-not-top-level
  "(define f (method (x) (define-for-macros (define y 1)) x))"
  ""
  :compile-error "define-for-macros must be at top level")

 (macro-never-stops
  "(define-macro forever () '(forever))
   (forever)"
  ""
  :compile-error "one never stops")

 ;; The count of expansions is the top-level form's: a define-macro inside
 ;; it does not start it again (Bugs10 L12)
 (macro-count-not-reset-by-define-macro
  "(define-macro one () 1)
(define-macro many (n) `(begin ,@(map (method (i) '(one)) (range from: 0 up-to: n))))
(begin
  (define x (many 60000))
  (define-macro dummy () 1)
  (define y (many 60000))
  (format #t \"~s~%\" (+ x y)))"
  ""
  :compile-error "one never stops")

 ;; Uses of macros nested in arguments are not a macro that never
 ;; stops, however deep they go (Bugs08 C20).  One whose expansion grows
 ;; forever is: tests/driver/run.sh, since it nests deeper than this
 ;; runner's stack.
 (macro-nested-uses-stop
  "(define-macro count-down (n) (if (= n 0) 0 `(+ 1 (count-down ,(- n 1)))))
   (define-macro inc (x) `(+ ,x 1))
   (print (list (count-down 600) (inc (inc (inc 0)))))"
  "(600 3)
")

 (macro-and-variable
  "(define-macro m () 1)
   (define m 2)"
  ""
  :compile-error "m is a macro")

 ;; ,@ splices the elements of any collection, not only a list's
 (splice-collections
  "(print `(1 ,@(vector 2 3 4) 5))
   (print `(1 ,@(list 2 3) 5))
   (print `(1 ,@(range from: 2 up-to: 5) 5))
   (print `(1 ,@\"ab\" 5))
   (print `(,@(list 1 2) . 3))
   (print `#(1 ,@(vector 2 3)))
   (define l (list 9 8))
   (print (id? (cdr `(0 ,@l)) l))
   (print (handler-case `(1 ,@5) ((<error>) 'error)))"
  "(1 2 3 4 5)
(1 2 3 5)
(1 2 3 4 5)
(1 #\\a #\\b 5)
(1 2 . 3)
#(1 2 3)
#f
error
")

 ;; An error of the argument count in a macro's body is the body's, not
 ;; the call's.
 (macro-body-wrong-arguments
  "(define-macro m (a) (car))
   (m 1)"
  ""
  :compile-error "macro m: wrong number of arguments (0)")

 (macro-wrong-arguments-form
  "(define-macro m (a) a)
   (m 1 2)"
  ""
  :compile-error "macro m: wrong number of arguments in (m 1 2)")
 ;; Each list, string and vector a macro makes is an object of its own,
 ;; however like another it is; one expansion's is one object.
 (macro-made-literals
  "(define-macro mv () (vector 1 2))
(define v1 (mv))
(define v2 (mv))
(set! (element v1 0) 99)
(print (list v1 v2))
(define-macro ms () (concatenate \"a\" \"b\"))
(define-macro two () (bind ((s (concatenate \"x\" \"y\"))) (list 'list s s)))
(define-method f () (mv))
(print (list (id? (f) (f)) (id? (ms) (ms)) (= (ms) (ms))))
(bind ((p (two))) (print (id? (first p) (second p))))"
  "(#(99 2) #(1 2))
(#t #f #t)
#t
")
 ;; A define-module a macro makes defines the module where the macro is used,
 ;; and a module that uses it can be defined after.
 (macro-made-module
  "(define-macro defmod (name) `(define-module ,name (use dylan) (export foo)))
(defmod mm)
(define-module other (use dylan) (use mm))
(print 'done)"
  "done
")
 ;; Chapter 15: a symbol is spelled as it is first entered. One a macro
 ;; makes while a form is compiled is entered before a later form spells it.
 (macro-made-symbol-spelling
  "(define-macro m () (list 'quote (as <symbol> \"MiXeD\")))
(print (m))
(print 'mixed)
(print (as <symbol> \"MIXED\"))
(define-macro k () (as <keyword> \"KeY\"))
(print (k))
(print key:)
(define-macro n2 () (list 'quote (as <symbol> \"FreSh\")))
(print (n2))"
  "MiXeD
MiXeD
MiXeD
KeY:
KeY:
FreSh
")
 ;; Macro bodies run in a compile-time environment apart from the program,
 ;; in both implementations: the program's own functions are not there ...
 (macro-bodies-apart-from-program
  "(define helper (method (x) (list x x)))
(define-macro use-helper (x) (helper x))
(print (use-helper 3))"
  ""
  :compile-error "macro use-helper: the variable helper@compile-time has no value")
 ;; ... and the program cannot see what define-for-macros defines.
 (define-for-macros-apart-from-program
  "(define-for-macros
  (define counter 0)
  (define twice (method (x) (* 2 x))))
(define-macro next-count () (set! counter (+ counter 1)) (twice counter))
(print (list (next-count) (next-count)))
(define counter 100)
(print counter)
(print (next-count))
(print (twice 5))"
  "(2 4)
100
6
"
  :error "the variable twice@dylan-user has no value")
 ;; The library's generic functions are both environments', but a method
 ;; one adds is its own: define-for-macros's are not the program's ...
 (compile-time-methods-apart-from-program
  "(define-for-macros
  (define-method binary+ ((a <string>) (b <string>)) (concatenate a b)))
(define-macro joined () (+ \"a\" \"b\"))
(print (joined))
(print (handler-case (+ \"a\" \"b\") ((<error>) \"no method\")))"
  "\"ab\"
\"no method\"
")
 ;; ... nor are the program's the macros' (Bugs07 L5).
 (program-methods-apart-from-macros
  "(define-method binary+ ((a <string>) (b <string>)) (concatenate a b))
(define-macro m () (handler-case (+ \"a\" \"b\") ((<error>) \"no method\")))
(print (m))
(print (+ \"a\" \"b\"))"
  "\"no method\"
\"ab\"
")
 ;; The modules define-for-macros defines are its own too.
 (compile-time-module-apart-from-program
  "(define-for-macros (define-module dylan-user (use dylan exclude: (car))))
(print (car '(1 2)))"
  "1
")
 (compile-time-module-unknown-to-program
  "(define-for-macros (define-module foo (use dylan) (export bar)))
(define-module app (use dylan) (use foo))
(print 'ok)"
  ""
  :compile-error "unknown module foo")
 ;; A second define-macro replaces the macro for the forms after it (chapter 16).
 (macro-defined-twice
  "(define-macro m () 1)
(print (m))
(define f (method () (m)))
(define-macro m () 2)
(print (m))
(print (f))
(define-macro m (x) `(list ,x ,x))
(print (m 3))"
  "1
2
1
(3 3)
")
 ;; A bad define-module is reported in the same words by both
 ;; implementations.
 (define-module-uses-itself
  "(define-module m1 (use dylan) (use m1))"
  ""
  :compile-error "define-module: modules m1 use each other")
 (define-modules-use-each-other
  "(define-module a (use dylan) (use b))
(define-module b (use dylan) (use a))"
  ""
  :compile-error "define-module: modules a use each other")
 (define-module-exports-imported
  "(define-module m4 (use dylan) (export car))"
  ""
  :compile-error "define-module: cannot export car, which is imported")
 (define-module-creates-imported
  "(define-module m4 (use dylan) (create car))"
  ""
  :compile-error "define-module: cannot create car, which is imported")
 ;; The same with the use after the clause (Bugs05 C22).
 (define-module-exports-imported-later
  "(define-module m4 (export car) (use dylan))"
  ""
  :compile-error "define-module: cannot export car, which is imported")
 (define-module-creates-imported-later
  "(define-module m4 (create kar) (use dylan rename: ((car => kar))))"
  ""
  :compile-error "define-module: cannot create kar, which is imported")
 (define-module-dylan
  "(define-module dylan (use dylan))"
  ""
  :compile-error "define-module: the dylan module cannot be redefined")
 (define-module-bad-name
  "(define-module 5)"
  ""
  :compile-error "define-module: bad module name 5")
 (define-module-unknown-clause
  "(define-module m5 (frob))"
  ""
  :compile-error "define-module: unknown clause (frob)")
 ;; A use clause's option lists must be lists, and proper
 (define-module-rename-not-a-list
  "(define-module m5 (use dylan rename: x))"
  ""
  :compile-error "not a list: x")
 (define-module-import-improper
  "(define-module m5 (use dylan import: (car . cdr)))"
  ""
  :compile-error "not a list: cdr")
 (define-module-exclude-not-a-list
  "(define-module m5 (use dylan exclude: 5))"
  ""
  :compile-error "not a list: 5")
 (define-module-export-improper
  "(define-module m5 (use dylan import: (car) export: (car . x)))"
  ""
  :compile-error "not a list: x")
 (define-module-unknown-module
  "(define-module m5 (use nosuch))"
  ""
  :compile-error "unknown module nosuch")
 (define-module-import-not-exported
  "(define-module m5 (use dylan import: (nosuch)))"
  ""
  :compile-error "define-module: nosuch is not exported from dylan")
 ;; import: and export: take the name all, not the keyword all:, and a
 ;; keyword in an import list is no name (Bugs07 B14)
 (define-module-import-all-keyword
  "(define-module m5 (use dylan import: all:))"
  ""
  :compile-error "define-module: bad import: all:")
 (define-module-export-all-keyword
  "(define-module m5 (use dylan export: all:))"
  ""
  :compile-error "define-module: bad export: all:")
 (define-module-import-keyword
  "(define-module m5 (use dylan import: (car: cdr)))"
  ""
  :compile-error "define-module: bad rename car:")
 (define-module-prefix-not-a-string
  "(define-module m5 (use dylan prefix: 5))"
  ""
  :compile-error "define-module: prefix: must be a string, not 5")
 (define-module-option-twice
  "(define-module m5 (use dylan import: (car) import: (cdr)))"
  ""
  :compile-error "define-module use clause: option import: given twice")
 (define-module-two-variables-one-name
  "(define-module m5 (use dylan rename: ((car => kar))) (use dylan rename: ((cdr => kar))))"
  ""
  :compile-error "define-module: two variables named kar in m5")
 ;; A macro's expansion may quote only what a compiled program can have
 ;; as a constant: not an object the macro made, as a table or a function.
 (macro-quotes-an-object
  "(define-macro m () (list 'quote (list 1 (make <table>))))
(print (m))"
  ""
  :compile-error "a compiled program cannot have {table} as a constant"
  :compiler-only t)
 (macro-quotes-a-function
  "(define-macro m () (list 'quote (vector print)))
(print (m))"
  ""
  :compile-error "a compiled program cannot have {the generic function print} as a constant"
  :compiler-only t)
 ;; Nor a list or vector that holds itself, though it may share parts.
 (macro-quotes-a-circular-vector
  "(define-macro m () (bind ((v (vector 1 2))) (set! (element v 0) v) (list 'quote v)))
(print (size (m)))"
  ""
  :compile-error "a compiled program cannot have a circular vector as a constant"
  :compiler-only t)
 (macro-quotes-a-circular-list
  "(define-macro m () (bind ((l (list 1 2))) (set! (cdr (cdr l)) l) (list 'quote l)))
(print (car (m)))"
  ""
  :compile-error "a compiled program cannot have a circular list as a constant"
  :compiler-only t)
 ;; Code that holds itself is refused, naming the macro (Bugs07 B12);
 ;; shared code is not circular.
 (macro-expands-to-circular-code
  "(define-macro circ () (bind ((l (list 'list 1))) (set! (cdr (cdr l)) (cdr l)) l))
(print (circ))"
  ""
  :compile-error "macro circ: its expansion is circular")
 (macro-expands-to-circular-nested-code
  "(define-macro circ ()
  (bind ((inner (list 'list 1)) (outer (list 'list inner)))
    (set! (cdr (cdr inner)) (list outer))
    outer))
(print (circ))"
  ""
  :compile-error "macro circ: its expansion is circular")
 (macro-expands-to-shared-code
  "(define-macro twice ()
  (bind ((part (list '+ 1 2)))
    (list 'list part part (list 'list part))))
(print (twice))"
  "(3 3 (3))
")
 (macro-quotes-shared-parts
  "(define-macro m ()
  (bind ((l (list 1 2)) (v (vector l l)))
    (list 'quote (list v v (as <list> (range from: 0 size: 100000))))))
(bind ((x (m)))
  (print (id? (first x) (second x)))
  (print (element (first x) 1))
  (print (size (third x))))"
  "#t
(1 2)
100000
")
 ;; A part shared by parts shared in turn is made once, not once for each
 ;; of the 2^40 ways to reach it (Bugs07 C17).
 (macro-quotes-deeply-shared-parts
  "(define-macro dag (n)
  (bind ((x '(leaf)) (v #(leaf)))
    (for ((i 0 (+ i 1))) ((= i n)) (set! x (list x x)) (set! v (vector v v)))
    (list 'quote (list x v))))
(bind ((d (dag 40)))
  (print (id? (first (first d)) (second (first d))))
  (print (id? (element (second d) 0) (element (second d) 1))))"
  "#t
#t
")
 ;; A <unicode-string> it quotes stays one, though its characters fit in
 ;; a byte (Bugs06 C15).
 (macro-quotes-a-unicode-string
  "(define-macro m () (list 'quote (as <unicode-string> \"ab\")))
(define s (m))
(print (object-class s))
(set! (element s 0) (as <character> 955))
(print (as <integer> (element s 0)))
(define-macro m2 () (list 'quote (list \"ab\" (as <unicode-string> \"ab\") (vector (as <unicode-string> \"\")))))
(define l (m2))
(print (map object-class (list (first l) (second l) (element (third l) 0))))
(print (list (id? (first l) (second l)) (= (first l) (second l))))"
  "{the class <unicode-string>}
955
({the class <byte-string>} {the class <unicode-string>} {the class <unicode-string>})
(#f #t)
")
 (macro-quotes-constants
  "(define-macro m () (list 'quote (list 1 \"a\" #\\b 'c d: 2.5 1/2 #t #f '() (vector 1 2))))
(print (m))"
  "(1 \"a\" #\\b c d: 2.5 1/2 #t #f () #(1 2))
")
 ;; break in a macro's body, or in define-for-macros, reports its message
 ;; and carries on, as in a program that runs with no one at a terminal.
 (break-in-macro-body
  "(define-for-macros (break \"c ~a\" 2))
(define-macro m (x) (break \"b\") x)
(print (m 1))"
  "1
")
 ;; A macro's name cannot be a generic function's, a class's, a slot's
 ;; getter or setter, nor assigned (Bugs05 L13).
 (macro-name-as-generic-function
  "(define-macro m () 1)
(define-generic-function m (x))"
  ""
  :compile-error "define-generic-function of m: m is a macro")
 (macro-name-as-class
  "(define-macro m () 1)
(define-class m (<object>))"
  ""
  :compile-error "define-class of m: m is a macro")
 (macro-name-as-slot-getter
  "(define-macro m () 1)
(define-class <z> (<object>) (m init-value: 3))"
  ""
  :compile-error "m is a macro: it cannot be used as a variable")
 (macro-name-as-slot-setter
  "(define-macro m () 1)
(define-slot <object> q setter: m init-value: 3)"
  ""
  :compile-error "m is a macro: it cannot be used as a variable")
 (macro-name-assigned
  "(define-macro m () 1)
(set! m 3)"
  ""
  :compile-error "m is a macro: it cannot be used as a variable")
 ;; Chapter 16: a macro's body is ordinary Dylan -- an error the host
 ;; detects in it is the Dylan error, which the body's handlers see
 ;; first, and is worded as Dylan's (Bugs05 B2).
 (macro-body-host-error-handled
  "(define-macro safe-div (a b) (handler-case (/ a b) ((<error> condition: c) 0)))
(print (safe-div 1 0))
(define-macro safe-car (a) (handler-case (car a) ((<error> condition: c) (format #f \"~a\" c))))
(print (safe-car 5))
(define-macro safe-expt () (handler-case (expt 0 -1) ((<error> condition: c) (format #f \"~a\" c))))
(print (safe-expt))"
  "0
\"not a list: 5\"
\"division by zero\"
")
 (macro-body-host-error-unhandled
  "(define-macro bad-car (a) (car a))
(print (bad-car 5))"
  ""
  :compile-error "macro bad-car: not a list: 5")
 ;; Top level is a top-level form, a form of a top-level begin, or the
 ;; expansion of a top-level macro call -- not a form in a when, though no
 ;; method encloses it (Bugs05 B13).
 (define-module-in-when
  "(when #t (define-module m1 (use dylan) (export v)))
(print 1)"
  ""
  :compile-error "define-module must be at top level")
 (define-macro-in-call
  "(print (define-macro mm () 1))"
  ""
  :compile-error "define-macro must be at top level")
 (define-for-macros-in-if
  "(if #t (define-for-macros (define zz 1)) #f)"
  ""
  :compile-error "define-for-macros must be at top level")
 (top-level-begin-and-expansion
  "(begin (define-macro mm () 1) (print (mm)))
(define-macro dm () '(begin (define-macro m3 () 3) (print (m3))))
(dm)
(define-macro dmod () '(define-module m2 (use dylan)))
(dmod)
(print 'done)"
  "1
3
done
")
 ;; Errors in defining and using macros, backquote and handlers, worded
 ;; alike, each form shown as write writes it (Bugs05 B17).
 (define-method-of-macro-name
  "(define-macro m () 1) (define-method m () 3)"
  ""
  :compile-error "define-method of m: m is a macro")
 (define-macro-name-a-variable
  "(define m 1) (define-macro m () 2)"
  ""
  :compile-error "define-macro: m is defined as a variable too")
 ;; A definition counts though it never runs (Bugs07 B13)
 (define-macro-name-defined-in-a-method
  "(define-method f () (define m 5))
(define-macro m () 1)
(print (m))"
  ""
  :compile-error "define-macro: m is defined as a variable too")
 (define-macro-name-defined-never
  "(if #f (define m 5) #f)
(define-macro m () 1)
(print (m))"
  ""
  :compile-error "define-macro: m is defined as a variable too")
 (define-macro-name-a-slot-getter-in-a-method
  "(define-class <c> (<object>))
(define-method f () (define-slot <c> s))
(define-macro s () 1)
(print (s))"
  ""
  :compile-error "define-macro: s is defined as a variable too")
 (define-macro-not-a-name
  "(define-macro \"m\" (x) 1)"
  ""
  :compile-error "define-macro: \"m\" is not a name")
 (define-macro-bad-parameter-list
  "(define-macro m (x . y) 1)"
  ""
  :compile-error "define-macro m: bad parameter list (x . y)")
 (define-macro-parameter-error-named
  "(define-macro m (x #rest) x)"
  ""
  :compile-error "define-macro m: method: #rest needs a variable name")
 (macro-call-improper
  "(define-macro m (x) x) (print (m . 5))"
  ""
  :compile-error "m: a call of a macro must be a proper list")
 (define-for-macros-error-named
  "(define-for-macros (error \"boom ~a\" 1))"
  ""
  :compile-error "define-for-macros: boom 1")
 ;; define-for-macros whose forms are not a proper list is a syntax error,
 ;; not a crash of dylanc (Bugs10 C11)
 (define-for-macros-dotted
  "(define-for-macros . 1)"
  ""
  :compile-error "define-for-macros: bad syntax")
 (define-for-macros-dotted-tail
  "(define-for-macros 1 . 2)"
  ""
  :compile-error "define-for-macros: bad syntax")
 (unquote-splicing-outside-backquote
  ",@x"
  ""
  :compile-error "unquote-splicing (,@) outside a backquote")
 (unquote-splicing-dotted-tail
  "(print `(1 . ,@(list 2)))"
  ""
  :compile-error "unquote-splicing (,@) not in a list")
 (handler-case-bad-clause
  "(handler-case 1 (() 1))"
  ""
  :compile-error "handler-case: bad clause (() 1)")
 (handler-bind-bad-options-written
  "(handler-bind (<error> car \"x\" 2) 1)"
  ""
  :compile-error "handler-bind: bad keyword options (\"x\" 2)")
 (generic-bad-parameter-written
  "(define-generic-function gf (#\\a))"
  ""
  :compile-error "define-generic-function: bad parameter #\\a")
 (slot-allocation-written
  "(define-class <a> (<object>) (s allocation: \"instance\"))"
  ""
  :compile-error "not \"instance\"")
 ;; define-slot and define-class on library classes, by the program and
 ;; by compile-time code, each unseen by the other (Bugs08 L4)
 (library-classes-apart-at-compile-time
  "(define-for-macros (define-slot <table> mt init-value: 'compile-time))
(define-for-macros (define-slot <deque> mq init-value: 'compile-time))
(define-for-macros (define-class <mtc> (<deque>)))
(define-slot <table> ps init-function: (method () (error \"a program slot\")))
(define-slot <deque> pt init-value: 'program)
(define-class <pc> (<deque>))
(define-macro m ()
  `(quote ,(list (size (make <deque>)) (size (direct-subclasses <deque>))
                 (mt (make <table>)) (mq (make <deque>)) (mq (make <mtc>))
                 (size (slot-descriptors <deque>)) (instance? (make <mtc>) <deque>))))
(print (handler-case (size (make <table>)) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (direct-subclasses <deque>))
(print (pt (make <deque>)))
(print (m))
(print (pt (make <pc>)))
(print (map slot-getter (slot-descriptors <deque>)))
(print (size (all-superclasses <pc>)))"
  "\"ERR: a program slot\"
({the class <pc>})
program
(0 1 compile-time compile-time compile-time 1 #t)
program
#({the generic function pt})
7
")
 ;; The compile-time world starts with the library's classes, not as the
 ;; program has changed them, and leaves its instances alone (Bugs08 L4)
 (compile-time-world-starts-with-library-classes
  "(define-slot <collection> pc init-value: 'program)
(define-class <ps> (<object>) (a init-value: 1))
(define-slot <simple-error> pe init-value: 'program)
(define e (make <simple-error> format-string: \"x\" format-arguments: '()))
(define-for-macros (define-slot <collection> mc init-value: 'compile-time))
(define-for-macros (define-slot <simple-error> me init-value: 'compile-time))
(define-macro m ()
  `(quote ,(list (mc (make <table>)) (mc '(1)) (size (slot-descriptors <table>))
                 (me (make <simple-error> format-string: \"y\" format-arguments: '()))
                 (size (slot-descriptors <simple-error>)))))
(print (m))
(print (list (pc (make <table>)) (pc '(1)) (size (slot-descriptors <table>))))
(print (list (pe e) (size (slot-descriptors <simple-error>))))
(print (pe (make <simple-error> format-string: \"z\" format-arguments: '())))"
  "(compile-time compile-time 1 compile-time 3)
(program program 1)
(program 3)
program
")
 ;; A define-macro of a special form's or a built-in macro's name is
 ;; accepted, but a call of the name still means the built-in form, at
 ;; top level too and in a built-in macro's expansion (user manual,
 ;; chapter 16; Bugs10 C3).
 (macro-names-of-built-in-forms
  "(define-macro if (#rest x) '(print 'user-if))
(define-macro bind (#rest x) '(print 'user-bind))
(define-macro set! (#rest x) '(print 'user-set))
(define-macro method (#rest x) '(print 'user-method))
(define-macro define-method (#rest x) '(print 'user-define-method))
(define-macro define (x) '(print 'user-define))
(define-macro when (#rest x) '(print 'user-when))
(if #t (print 'builtin-if) 0)
(when #t (print 'builtin-when))
(define x 5)
(bind ((y 1)) (set! x (+ x y)))
(define-method f () (if #t (list 'f x) 0))
(print (f))
(print ((method () 'm)))"
  "builtin-if
builtin-when
(f 6)
m
")

 ;; A program's macros are expanded in the order they are written inside
 ;; the built-in syntax: a set!'s place before its value; a for's inits,
 ;; steps, end test and results, then body; a dotimes's count, result and
 ;; body; a handler-case's protected form, then each clause's type, test,
 ;; description and body; a handler-bind's parts.  In both (Bugs10 B15)
 (macros-expanded-in-the-order-written
  "(define-for-macros (define counter 0))
(define-macro next () (set! counter (+ counter 1)) counter)
(format #t \"~s~%\" (bind ((v (vector 0 0 0))) (set! (element v (next)) (next)) v))
(format #t \"~s~%\" (for ((i (next) 0)) (#t (list i (next)))))
(format #t \"~s~%\" (handler-case (list (next)) ((<error>) (next))))
(format #t \"~s~%\" (dotimes (i (next) (list i (next))) (next)))
(format #t \"~s~%\" (for ((i (next) (+ i (next))) (j (next) (+ j (next)))) ((> i 100) (list i j (next))) (next)))
(format #t \"~s~%\" (bind-exit (done) (for ((i (next) (+ i (next)))) () (if (> i 200) (done i) (next)))))
(format #t \"~s~%\" (handler-case (list (next))
                    ((<error> test: (method (c) (list (next)))) (next))
                    ((<warning> description: \"x\") (next))))
(format #t \"~s~%\" (handler-bind (<error> (method (c n) (list (next))) test: (method (c) (list (next)))) (list (next))))"
  "#(0 2 0)
(3 4)
(5)
(7 8)
(106 115 14)
203
(19)
(25)
")
 ;; The macros in a method are expanded in the order written: those of
 ;; its keyword defaults before those of its body (Bugs11 L6)
 (macros-in-keyword-defaults-first
  "(define-for-macros (define counter 0))
(define-macro next () (set! counter (+ counter 1)) counter)
(define-method m (#key (k (next)) (j (next))) (list k j (next)))
(print (m))
(print ((method (#key (k (next))) (list k (next)))))
(print (bind-methods ((f (#key (k (next))) (list k (next)))) (list (f) (next))))
(print (m k: 'given))"
  "(1 2 3)
(4 5)
((6 7) 8)
(given 2 3)
")
)
