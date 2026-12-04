;;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;;
;;;; Test programs for the library (Phase 8), in the form of cases.lisp.
;;;; Most are the manual's own examples, with the results it gives; where
;;;; the manual leaves an order unspecified, the test does not depend on it.

(
 ;; Chapter 9
 (comparisons
  "(print (list (= 1 1.0) (id? 1 1.0) (= 1/2 0.5) (/= 1 2) (= 'a 'a 'a)))
   (print (list (< 1 2 3) (< 1 3 2) (> 3 2 1) (<= 1 1 2) (>= 2 2 3)))
   (print (list (< #\\a #\\b) (< \"abc\" \"abd\") (< \"ab\" \"abc\") (< \"b\" \"abc\")))
   (print (list (= '(1 2) (list 1 2)) (= #(1 2) '(1 2)) (= \"ab\" \"ab\") (= '(1 . 2) (cons 1 2))
                (= '(1 2) '(1 2 3))))
   (print (list (= (=hash 3) (=hash 3.0)) (= (=hash \"xy\") (=hash (concatenate \"x\" \"y\")))))"
  "(#t #f #t #t #t)
(#t #f #t #t #f)
(#t #t #t #f)
(#t #t #t #t #f)
(#t #t)
")

 ;; Chapter 14
 (numbers
  "(print (list (+) (*) (+ 5) (- 5) (/ 2) (+ 1 2 3) (- 10 1 2) (* 2 3 4) (/ 1 2 4)))
   (print (list (+ 1/2 1/3) (* 2 0.5) (+ 1 1.5s0)))
   (bind ((q r (floor/ 7 2))) (print (list q r)))
   (bind ((q r (floor/ -7 2))) (print (list q r)))
   (bind ((q r (ceiling/ 7 2))) (print (list q r)))
   (bind ((q r (round/ 5 2))) (print (list q r)))
   (bind ((q r (truncate/ -7 2))) (print (list q r)))
   (bind ((q r (floor 3.5))) (print (list q r)))
   (bind ((q r (round 2.5))) (print (list q r)))
   (bind ((q r (truncate -3.5))) (print (list q r)))
   (bind ((q r (floor 7/2))) (print (list q r)))
   (print (list (modulo -7 2) (remainder -7 2) (modulo 7.5 2)))
   (print (list (abs -3) (abs 2.5) (min 3 1 2) (max 3 1 2) (gcd 12 18) (lcm 4 6) (gcd) (lcm)))
   (print (list (expt 2 10) (expt 2 -2) (expt 2/3 2) (expt 2.0 3) (sqrt 16) (sqrt 2)))
   (print (list (zero? 0) (positive? -1) (negative? -1) (even? 4) (odd? 4) (integral? 2.0)
                (integral? 1/2)))
   (print (list (numerator 6/4) (denominator 6/4) (rationalize 0.5) (rationalize 0.1)))
   (print (list (logand 12 10) (logior 12 10) (logxor 12 10) (lognot 0) (ash 1 10) (ash -8 -1)
                (logbit? 2 4) (logand) (logior)))
   (print (list (exp 0) (log 1) (sin 0) (atan2 1 1)))
   (print (list (real-part 3) (imag-part 3) (make-rectangular 2 0) (as <single-float> 1/2)))"
  "(0 1 5 -5 1/2 6 7 24 1/8)
(5/6 1.0 2.5s0)
(3 1)
(-4 1)
(4 -1)
(2 1)
(-3 -1)
(3 0.5)
(2 0.5)
(-3 -0.5)
(3 1/2)
(1 -1 1.5)
(3 2.5 1 3 6 12 0 1)
(1024 1/4 4/9 8.0 4.0 1.4142135623730951)
(#t #f #t #t #f #t #f)
(3 2 1/2 1/10)
(8 14 6 -1 1024 -4 #t -1 0)
(1.0 0.0 0.0 0.7853981633974483)
(3 0 2 0.5s0)
")

 ;; Chapters 15 and 16
 (symbols-and-characters
  "(print (as <symbol> \"bar\"))
   (print (id? 'FOO (as <symbol> \"Foo\")))
   (print (as <keyword> \"foo\"))
   (print (list (as <string> 'baz) (as <string> 'bar:)))
   (print (list (as-uppercase #\\a) (as-lowercase #\\A) (as <integer> #\\A) (as <character> 97)))"
  "bar
#t
foo:
(\"baz\" \"bar\")
(#\\A #\\a 65 #\\a)
")

 ;; Chapter 17: the manual's examples
 (functional
  "(define-method sum ((numbers <sequence>)) (reduce1 + numbers))
   (define-method square ((x <number>)) (* x x))
   (define-method square-all ((coords <sequence>)) (map square coords))
   (define distance (compose sqrt sum square-all))
   (print (distance '(3 4 5)))
   (define female? (method (name) (member? name #(michelle anne roseanne))))
   (print (map female? '(michelle arnold roseanne)))
   (print (map (complement female?) '(michelle arnold roseanne)))
   (print (map (curry + 1) '(3 4 5)))
   (define yuppify (rcurry concatenate \", ayup\"))
   (print (yuppify \"I'm from New Hampsha\"))
   (print ((always 1) 'x 'y 'z))
   (print ((always #t) #f #f))
   (print (list ((disjoin even? zero?) 3) ((disjoin odd? zero?) 3) ((conjoin odd? positive?) 3)
                ((conjoin odd? negative?) 3) (identity 'same)))"
  "7.0710678118654755
(#t #f #t)
(#f #t #f)
(4 5 6)
\"I'm from New Hampsha, ayup\"
1
#t
(#f #t #t #f same)
")

 ;; Chapter 12: functions for collections, the manual's examples.  map-into
 ;; passes the function the source collections' elements only, as the
 ;; chapter's prose and design note 27 say; its one example, which also
 ;; passes the target's, disagrees (README.md, "Differences").
 (collections
  "(print (do (method (a b) (print (+ a b))) '(100 100 200 200) '(1 2 3 4)))
   (print (map + '(100 100 200 200) '(1 2 3 4)))
   (print (map-as <vector> + '(100 100 200 200) '(1 2 3 4)))
   (define x (list 100 100 200 200))
   (print (map-into x + '(1 2 3 4)))
   (print x)
   (print (list (any? > '(1 2 3 4) '(5 4 3 2)) (any? even? '(1 3 5 7))))
   (print (list (every? > '(1 2 3 4) '(5 4 3 2)) (every? odd? '(1 3 5 7))))
   (define high-score 10)
   (print (list (reduce max high-score '(3 1 4 1 5 9)) (reduce max high-score '(3 12 9 8 8 6))))
   (print (reduce1 + '(1 2 3 4 5)))
   (define flavors #(chocolate pistachio pumpkin))
   (print (list (member? 'chocolate flavors) (member? 'banana flavors)))
   (define has-nuts? (method (f) (id? f 'pistachio)))
   (print (list (find-key flavors has-nuts?) (element flavors 1)))
   (define double (method (n) (* 2 n)))
   (define numbers (list 10 13 16 19))
   (print (replace-elements! numbers odd? double))
   (define y (list 'a 'b 'c 'd 'e 'f))
   (print (fill! y 3 start: 2))
   (print (list (size '(1 2 3)) (size #(1 2)) (size \"abc\") (empty? '()) (empty? #(1))))
   (print (key-sequence #(a b c)))"
  "101
102
203
204
#f
(101 102 203 204)
#(101 102 203 204)
(1 2 3 4)
(1 2 3 4)
(#t #f)
(#f #t)
(10 12)
15
(#t #f)
(1 pistachio)
(10 26 16 38)
(a b 3 3 3 3)
(3 2 3 #t #f)
{range 0 by 1 size 3}
")

 ;; Chapter 12: functions for sequences, the manual's examples
 (sequences
  "(define numbers '(3 4 5))
   (print (add numbers 1))
   (print numbers)
   (print (add! (list 3 4 5) 1))
   (print (list (add-new '(3 4 5) 1) (add-new '(3 4 5) 4)))
   (print (list (add-new! (list 3 4 5) 1) (add-new! (list 3 4 5) 4)))
   (print (remove '(3 1 4 1 5 9) 1))
   (print (remove! (list 3 1 4 1 5 9) 1))
   (print (remove '(1 1 1 2) 1 count: 2))
   (print (choose even? '(3 1 4 1 5 9)))
   (print (choose-by even? (range from: 1) '(a b c d e f g h i)))
   (print (intersection '(john paul george ringo) '(richard george edward charles john)))
   (print (sort (union '(butter flour sugar salt eggs) '(eggs butter mushrooms onions salt))
                test: (method (a b) (< (as <string> a) (as <string> b)))))
   (print (remove-duplicates '(spam eggs spam sausage spam spam spam)))
   (define hamlet '(to be or not to be))
   (print (list (id? hamlet (copy-sequence hamlet)) (copy-sequence hamlet start: 2 end: 4)))
   (print (concatenate-as <string> '(#\\n #\\o #\\n) '(#\\f #\\a #\\t)))
   (print (concatenate-as <vector> '(0 1 2) '(3 4 5) '(6 7 8)))
   (print (concatenate \"low-\" \"calorie\"))
   (print (concatenate '(0 1 2) '(3 4 5) '(6 7 8)))
   (define phrase (copy-sequence \"I hate oatmeal.\"))
   (print (replace-subsequence! phrase \"like\" start: 2))
   (define bim '(bim bam boom))
   (print (list (reverse bim) bim (reverse! (list 'bim 'bam 'boom))))
   (define digits '(3 1 4 1 5 9))
   (print (list (sort digits) digits (sort! (list 3 1 4 1 5 9)) (sort #(3 1 2) test: >)))
   (print (sort '((b . 1) (a . 1) (c . 0) (d . 1)) test: (method (x y) (< (cdr x) (cdr y)))))
   (print (list (first '(a b c)) (second '(a b c)) (third '(a b c)) (last '(emperor of china))))
   (define v (vector 1 2 3))
   (set! (first v) 'one)
   (set! (last v) 'three)
   (print v)
   (print (subsequence-position \"Ralph Waldo Emerson\" \"Waldo\"))
   (print (subsequence-position \"abcabc\" \"bc\" count: 2))"
  "(1 3 4 5)
(3 4 5)
(1 3 4 5)
((1 3 4 5) (3 4 5))
((1 3 4 5) (3 4 5))
(3 4 5 9)
(3 4 5 9)
(1 2)
(4)
(b d f h)
(john george)
(butter eggs flour mushrooms onions salt sugar)
(spam eggs sausage)
(#f (or not))
\"nonfat\"
#(0 1 2 3 4 5 6 7 8)
\"low-calorie\"
(0 1 2 3 4 5 6 7 8)
\"I like oatmeal.\"
((boom bam bim) (bim bam boom) (boom bam bim))
((1 1 3 4 5 9) (3 1 4 1 5 9) (1 1 3 4 5 9) #(3 2 1))
((c . 0) (b . 1) (a . 1) (d . 1))
(a b c china)
#(one 2 three)
6
4
")

 ;; subsequence-position reads BIG as it searches, so an unbounded sequence
 ;; is searched too; an empty pattern occurs at every index, the end
 ;; included (chapter 12).
 (subsequence-position-searches-lazily
  "(print (subsequence-position (range from: 0) '(5 6)))
   (print (subsequence-position (range from: 0 by: 2) '(100 102)))
   (print (subsequence-position (range from: 0) '() count: 3))
   (print (list (subsequence-position '(1 2 3) '() count: 4)
                (subsequence-position '(1 2 3) '() count: 5)
                (subsequence-position '() '())
                (subsequence-position '() '(1))))
   (print (list (subsequence-position \"aaaa\" \"aa\" count: 3)
                (subsequence-position \"aaaa\" \"aa\" count: 4)
                (subsequence-position \"abcabcab\" \"cab\" count: 2)
                (subsequence-position #(1 2 3 4) #(3 4 5))))
   (print (subsequence-position \"abcabc\" \"ABC\" count: 2
                                test: (method (a b) (= (as-uppercase a) b))))
   (define-class <ssp-seq> (<sequence>) (items init-value: '(3 1 4 1 5)))
   (define-method initial-state ((b <ssp-seq>)) (if (empty? (items b)) #f (items b)))
   (define-method next-state ((b <ssp-seq>) s) (if (empty? (cdr s)) #f (cdr s)))
   (define-method current-element ((b <ssp-seq>) s) (car s))
   (print (list (subsequence-position (make <ssp-seq>) '(1 5))
                (subsequence-position (make <ssp-seq>) '(1) count: 2)))"
  "5
50
2
(3 #f 0 #f)
(2 #f 5 #f)
3
(3 3)
")

 ;; Chapter 12: lists
 (lists
  "(print (list (cons 1 2) (cons 1 '(2 3 4 5)) (list 1 2 3) (list (+ 4 3) (- 4 3))))
   (print (list* 1 2 3 '(4 5 6)))
   (print (list (car '(4 5 6)) (car '()) (cdr '(4 5 6)) (cdr '())))
   (define x (list 4 5 6))
   (print (set! (car x) 9))
   (print (set! (cdr x) '(a b c)))
   (print x)
   (print (list (caddr '(1 2 3)) (cadr '(1 2 3)) (cddr '(1 2 3)) (caar '((1) 2))))
   (define y (list 1 2 3))
   (set! (caddr y) 'three)
   (print y)
   (print (append '(1 2) '(3) '() '(4 5)))
   (print (find-pair 'b '((a . 1) (b . 2))))
   (print (member? 2 '(1 2 3)))
   (define circular (list 1 2 3))
   (set! (cdr (cddr circular)) circular)
   (print (list (size circular) (size '(1 2 3))))
   (print (make <list> size: 3 fill: 'x))
   (print (list (element '(a b c) 1) (element '(a b c) 5 default: 'none)))"
  "((1 . 2) (1 2 3 4 5) (1 2 3) (7 1))
(1 2 3 4 5 6)
(4 () (5 6) ())
9
(a b c)
(9 a b c)
(3 2 (3) 1)
(1 2 three)
(1 2 3 4 5)
(b . 2)
(2 3)
(#f 3)
(x x x)
(b none)
")

 ;; Chapter 12: vectors, strings, arrays
 (vectors-strings-arrays
  "(define v (make <vector> size: 3 fill: 0))
   (set! (element v 1) 'b)
   (print v)
   (print (list (aref #(7 8 9) 1) (element #(7 8 9) 5 default: 'none)))
   (define w (vector 7 8 9))
   (set! (aref w 1) 5)
   (print w)
   (print (dimensions (make <array> dimensions: '(4 4))))
   (define a (make <array> dimensions: '(2 3) fill: 0))
   (set! (aref a 1 2) 'x)
   (print (list (aref a 1 2) (aref a 0 0) (size a) (element a '(1 2))))
   (define s \"Van Gogh\")
   (print (list (as-lowercase s) (as-uppercase s) s))
   (define t2 (copy-sequence \"Van Gogh\"))
   (as-uppercase! t2)
   (print t2)
   (print (make <string> size: 3 fill: #\\z))
   (print (list (element \"abc\" 1) (size \"\") (reverse \"abc\") (as <list> \"ab\")))
   (display \"display: no quotes\")
   (newline)
   (write #\\a) (write #\\space) (display #\\b) (newline)"
  "#(0 b 0)
(8 none)
#(7 5 9)
(4 4)
(x 0 6 x)
(\"van gogh\" \"VAN GOGH\" \"Van Gogh\")
\"VAN GOGH\"
\"zzz\"
(#\\b 0 \"cba\" (#\\a #\\b))
display: no quotes
#\\a#\\spaceb
")

 ;; Chapter 12: stretchy vectors, deques, ranges, tables
 (more-collections
  "(define sv (make <stretchy-vector>))
   (dotimes (i 20) (add! sv (* i i)))
   (print (list (size sv) (element sv 19) (last sv)))
   (remove! sv 4)
   (print (list (size sv) (element sv 2)))
   (set! (size sv) 3)
   (print sv)
   (define d (make <deque>))
   (push d 2) (push d 1) (push-last d 3) (push-last d 4)
   (print d)
   (print (list (pop d) (pop-last d) (size d)))
   (dotimes (i 20) (push-last d i))
   (print (list (size d) (element d 0) (element d 21)))
   (print (as <list> (range from: 1 up-to: 5)))
   (print (as <list> (range from: 10 through: 1 by: -3)))
   (print (list (size (range)) (size (range up-to: 10 by: 3)) (member? 1000001 (range from: 1 by: 2))
                (member? 1000000 (range from: 1 by: 2))))
   (print (as <list> (reverse (range from: 1 through: 4))))
   (print (as <list> (copy-sequence (range from: 0 by: 5) start: 2 end: 5)))
   (print (as <list> (intersection (range from: 0 up-to: 20 by: 2) (range from: 0 by: 3))))
   (print (= (range from: 1 up-to: 4) (range from: 1 through: 3)))
   (define tb (make <table>))
   (set! (element tb 'apple) 3)
   (set! (element tb \"pear\") 5)
   (set! (element tb 2) 'two)
   (print (list (element tb 'apple) (element tb (concatenate \"pe\" \"ar\")) (element tb 2.0)
                (element tb 'none default: 0) (size tb)))
   (remove-key! tb 'apple)
   (print (list (size tb) (element tb 'apple default: 'gone)))
   (dotimes (i 100) (set! (element tb i) (* i i)))
   (print (list (size tb) (element tb 99)))
   (print (reduce + 0 (map-as <list> (method (k) (if (instance? k <integer>) k 0)) (key-sequence tb))))"
  "(20 361 361)
(19 9)
{<stretchy-vector> 0 1 9}
{<deque> 1 2 3 4}
(1 4 2)
(22 2 19)
(1 2 3 4)
(10 7 4 1)
(#f 4 #t #f)
(4 3 2 1)
(10 15 20)
(0 6 12 18)
#t
(3 5 two 0 3)
(2 gone)
(101 9801)
4950
")

 ;; Printing
 (printing
  "(print (list 1 'sym key: \"str\" #\\c 1.5 1/3 #t #f '() #(1 2) '(a . b) ''quoted))
   (print <integer>)
   (print print)
   (print (make <table>))
   (print (singleton 3))
   (print (list 1.0e20 -0.1 100.0 1.5s0))
   (write-line \"line\")"
  "(1 sym key: \"str\" #\\c 1.5 1/3 #t #f () #(1 2) (a . b) (quote quoted))
{the class <integer>}
{the generic function print}
{table}
{singleton 3}
(1.0e20 -0.1 100.0 1.5s0)
\"line\"
")

 ;; Programs extend the library's generic functions.
 (extending
  "(define-class <money> (<object>) (cents init-keyword: cents:))
   (define-method binary+ ((a <money>) (b <money>)) (make <money> cents: (+ (cents a) (cents b))))
   (define-method binary= ((a <money>) (b <money>)) (= (cents a) (cents b)))
   (define-method binary< ((a <money>) (b <money>)) (< (cents a) (cents b)))
   (define-method =hash ((a <money>)) (cents a))
   (define-method print-object ((a <money>) stream escape?)
     (display \"$\" stream: stream) (display (cents a) stream: stream))
   (define a (make <money> cents: 150))
   (define b (make <money> cents: 250))
   (print (+ a b))
   (print (+ a b a))
   (print (list (= a (make <money> cents: 150)) (< a b) (max a b) (sort (list b a))))
   (define t (make <table>))
   (set! (element t a) 'found)
   (print (element t (make <money> cents: 150)))
   (define-class <countdown> (<sequence>) (from init-keyword: from:))
   (define-method initial-state ((c <countdown>)) (if (zero? (from c)) #f (from c)))
   (define-method next-state ((c <countdown>) state) (if (= state 1) #f (- state 1)))
   (define-method current-element ((c <countdown>) state) state)
   (define c (make <countdown> from: 4))
   (print (list (size c) (map-as <list> identity c) (element c 1) (reduce + 0 c)))
   (for-each ((x c) (y '(a b c d e))) () (display x) (display y))
   (newline)"
  "$400
$550
(#t #t $250 ($150 $250))
found
(4 (4 3 2 1) 3 10)
4a3b2c1d
")
 ;; slot-initialized? (chapter 6), shallow-copy, and what a static program
 ;; cannot do.
 (slots-and-copies
  "(define-class <p> (<object>) (x init-keyword: x:) (y init-value: 1) (z allocation: class)
     (v allocation: virtual))
   (define a (make <p>))
   (print (list (slot-initialized? a x) (slot-initialized? a y) (slot-initialized? a z)
                (slot-initialized? a v)))
   (set! (x a) 5)
   (print (slot-initialized? a x))
   (define b (shallow-copy a))
   (set! (x b) 6)
   (print (list (x a) (x b) (shallow-copy '(1 2)) (magnitude -3)))
   (define-method initialize ((p <p>) #key) (set! (y p) 99))
   (print (y (make <p>)))"
  "(#f #t #f #t)
#t
(5 6 (1 2) 3)
99
")
 (static-program
  "(add-method print (method (x) x))"
  ""
  :compile-error "add-method cannot be used"
  :compiler-only t)
 ;; Chapter 11: slot descriptors.  Chapter 10: function-arguments.
 (slot-descriptors
  "(define-class <p> (<object>) (x init-keyword: x: type: <integer>) (y init-value: 7 allocation: class)
     (v allocation: virtual))
   (define-class <q> (<p>) (x init-keyword: x: init-value: 1 type: <integer>) z)
   (define a (make <q> x: 5))
   (define sd (slot-descriptor a x))
   (print (list sd (slot-getter sd) (slot-setter sd) (slot-type sd) (slot-allocation sd)
                (init-keyword sd)))
   (bind ((v has (init-value sd))) (print (list v has)))
   (print (list (slot-value a sd) (init-function sd)))
   (set! (slot-value a sd) 9)
   (print (x a))
   (print (slot-descriptors <q>))
   (print (list (slot-allocation (slot-descriptor a y)) (slot-descriptor a print)
                (slot-type (slot-descriptor a z))))
   (bind ((r rest keys (function-arguments (method (a b #rest c #key d) a)))) (print (list r rest keys)))
   (bind ((r rest keys (function-arguments x))) (print (list r rest keys)))
   (bind ((r rest keys (function-arguments (method (#key) 1)))) (print (list r rest keys)))
   (set! (slot-value a sd) 'bad)"
  "({slot x} {the generic function x} {the generic function (setter x)} {the class <integer>} instance x:)
(1 #t)
(5 #f)
9
#({slot x} {slot y} {slot v} {slot z})
(class #f {the class <object>})
(2 #t (d:))
(1 #f #f)
(0 #f ())
"
  :error "bad is not an instance of")
 ;; Streams and format (an extension: the manual uses but does not define
 ;; them)
 (streams
  "(format #t \"~a and ~s~%\" \"display\" \"write\")
   (print (format #f \"<~d> ~~ ~a\" 42 'x))
   (define s (make <string-stream>))
   (print 'to-string stream: s)
   (write \"q\" stream: s)
   (format s \"~a\" 1/2)
   (print (stream-contents s))
   (display \"to standard error\" stream: *standard-error*)
   (newline stream: *standard-error*)
   (print (list (instance? *standard-output* <stream>) (instance? s <string-stream>)))"
  "display and \"write\"
\"<42> ~ x\"
\"to-string
\\\"q\\\"1/2\"
(#t #t)
")
 ;; A string stream's contents are a <byte-string> until a wide
 ;; character is put, a narrow <unicode-string> included (Bugs08 C13)
 (string-stream-widens-for-a-wide-character
  "(define s (make <string-stream>))
(display \"ab\" stream: s)
(display (as <unicode-string> \"cd\") stream: s)
(print (list (stream-contents s) (object-class (stream-contents s))))
(display (as <character> 955) stream: s)
(display \"ef\" stream: s)
(print (list (stream-contents s) (object-class (stream-contents s)) (size (stream-contents s))))
(define u (make <string-stream>))
(display (as <unicode-string> (list #\\x (as <character> 937))) stream: u)
(dotimes (i 100) (display \"z\" stream: u))
(print (list (size (stream-contents u)) (object-class (stream-contents u)) (element (stream-contents u) 1)))
(print (format #f \"~a ~s\" (as <unicode-string> (list (as <character> 955))) \"q\"))
(print (object-class (format #f \"~a\" 12)))"
  "(\"abcd\" {the class <byte-string>})
(\"abcdλef\" {the class <unicode-string>} 7)
(102 {the class <unicode-string>} #\\Ω)
\"λ \\\"q\\\"\"
{the class <byte-string>}
")
 ;; Many symbols, interned, in a table and given a slot, are found again
 ;; after collections, which may now move them (Bugs08 C22)
 (interned-symbols-after-collections
  "(define-slot <symbol> tag init-value: #f)
(define n 200000)
(define syms (make <vector> size: n))
(define t (make <table>))
(dotimes (i n)
  (bind ((s (as <symbol> (format #f \"k~a\" i))))
    (set! (element syms i) s)
    (set! (element t s) i)
    (when (zero? (remainder i 1000)) (set! (tag s) i))))
(dotimes (j 30) (make <vector> size: 100000))
(bind ((ok 0) (tags 0))
  (dotimes (i n)
    (bind ((s (as <symbol> (format #f \"K~a\" i))))
      (when (and (id? s (element syms i)) (= (element t s) i)) (set! ok (+ ok 1)))
      (when (and (zero? (remainder i 1000)) (= (tag s) i)) (set! tags (+ tags 1)))))
  (print (list ok tags)))
(print (list (id? 'k5 (as <symbol> \"k5\")) (element t 'k77) (as <string> 'k123)))"
  "(200000 200)
(#t 77 \"k123\")
")
 ;; A dotted list as an array's indices or dimensions, or made a range,
 ;; is the <type-error> of its tail (design note 16; Bugs08 C21)
 (dotted-list-as-indices-is-a-type-error
  "(define-method t1 (f)
  (handler-case (f)
    ((<type-error> condition: c) (format #f \"type-error: ~a\" c))
    ((<error> condition: c) (format #f \"error: ~a\" c))))
(define a (make <array> dimensions: '(2 2)))
(print (t1 (method () (element a '(1 . 2)))))
(print (t1 (method () (make <array> dimensions: '(2 . 3)))))
(print (t1 (method () (as <range> '(1 . 2)))))
(print (t1 (method () (set! (element a '(1 . 2)) 'x))))
(print (t1 (method () (element a '(1 . 2) default: 0))))
(print (t1 (method () (as <range> '(1 2 . 3)))))
(print (list (element a '(1 1)) (dimensions (make <array> dimensions: '(2 3))) (as <range> '(1 2 3))))"
  "\"type-error: 2 is not an instance of {the class <list>}\"
\"type-error: 3 is not an instance of {the class <list>}\"
\"type-error: 2 is not an instance of {the class <list>}\"
\"type-error: 2 is not an instance of {the class <list>}\"
\"type-error: 2 is not an instance of {the class <list>}\"
\"type-error: 3 is not an instance of {the class <list>}\"
(#f (2 3) {range 1 by 1 size 3})
")
 ;; A program's methods do not change the library's own work on its own
 ;; data (Bugs02 B10, Bugs08 C15): one program for each method
 (library-own-sort-of-keys
  "(define-method sort ((l <list>) #key test stable) '())
(define t (make <table>))
(set! (element t 0) 'a)
(set! (element t 1) 'b)
(print (list (map-as <vector> list (vector 1 2) t) (any? (method (a b) a) (vector 1 2) t)))"
  "(#((1 a) (2 b)) 1)
")
 (library-own-remove-duplicates
  "(define-method remove-duplicates ((l <list>) #key test) '())
(print (list (remove-duplicates! (as <stretchy-vector> '(1 1 2))) (remove-duplicates! (as <deque> '(1 1 2)))))"
  "({<stretchy-vector> 1 2} {<deque> 1 2})
")
 (library-own-string-case
  "(define-method map ((f <function>) (s <byte-string>) #rest more) \"mine\")
(define-method map-into ((s <byte-string>) (f <function>) (c <collection>) #rest more) \"mine2\")
(print (list (as-lowercase \"ABC\") (as-uppercase! (copy-sequence \"abc\"))))"
  "(\"abc\" \"ABC\")
")
 (library-own-member-of-keys
  "(define-method member? (v (l <list>) #key test) #f)
(define t (make <table>))
(set! (element t 0) 'a)
(set! (element t 1) 'b)
(print (map-into (vector 0 0) list t))"
  "#((a) (b))
")
 (library-own-vector-as-list
  "(define-method as ((c (singleton <list>)) (v <simple-object-vector>)) '(1 1))
(print (dimensions (make <array> dimensions: (vector 2 3) fill: 0)))
(pp (vector \"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\" \"bbbbbbbbbbbbbbbbbbbbbbbbbbbbbb\" \"cccccccccccccccccccccccccccccc\"))"
  "(2 3)
#(\"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\"
  \"bbbbbbbbbbbbbbbbbbbbbbbbbbbbbb\"
  \"cccccccccccccccccccccccccccccc\")
")
 (library-own-list-as-vector
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-method as ((c (singleton <simple-object-vector>)) (v <list>)) #(mine))
(define a (make <array> dimensions: '(2 2) fill: 0))
(print (list (key-sequence a) (as <array> '(1 2)) (try (method () (= a (shallow-copy a))))))"
  "((#(0 0) #(0 1) #(1 0) #(1 1)) #(1 2) #t)
")
 (library-own-range-as-list
  "(define-method as ((c (singleton <list>)) (r <range>)) '())
(print (list (map-as <table> - (vector 1 2)) (apply list (range from: 0 up-to: 3))
             (shallow-copy (range from: 0 up-to: 3))))"
  "({table 0 => -1 1 => -2} (0 1 2) (0 1 2))
")
 (library-own-truncate
  "(define-method truncate/ ((a <integer>) (b <integer>)) (values 0 0))
(print (key-sequence (make <array> dimensions: '(2 2) fill: 0)))"
  "(#(0 0) #(0 1) #(1 0) #(1 1))
")
 (library-own-float-division
  "(define-method ceiling/ ((a <float>) (b <float>)) (values 99 0))
(define-method floor/ ((a <float>) (b <float>)) (values 99 0))
(print (list (size (range from: 0.0 up-to: 1.0 by: 0.25)) (size (range from: 0.0 through: 1.0 by: 0.25))))"
  "(4 5)
")
 (library-own-abs
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-method abs ((x <integer>)) 'mine)
(print (list (lcm 4 6) (magnitude -3)
             (try (method () (intersection (range from: 0 up-to: 20 by: 2) (range from: 0 up-to: 20 by: 3))))))"
  "(12 3 {range 0 by 6 size 4})
")
 (library-own-float-rounding
  "(define-method round ((x <float>)) 0)
(define-method floor ((x <float>)) 0)
(define-method ceiling ((x <float>)) 0)
(print (list (member? 1.5 (range from: 0.0 by: 0.25 size: 10) test: =)
             (intersection (range from: 0.0 by: 0.5) (range from: 1.0 up-to: 3.0 by: 0.25))))"
  "(#t {range 1.0 by 0.5 size 4})
")
 (library-own-float-as-rational
  "(define-method as ((c (singleton <rational>)) (x <float>)) 0)
(define-method as ((c (singleton <integer>)) (x <float>)) 0)
(print (member? 2.0 (range from: 0 up-to: 5) test: =))"
  "#t
")
 (library-own-denominator
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-method denominator ((x <ratio>)) 1)
(print (try (method () (intersection (range from: 0 up-to: 5 by: 1/2) (range from: 0 up-to: 5 by: 1/3)))))"
  "{range 0 by 1 size 5}
")
 (library-own-names
  "(define-method print-object ((x <symbol>) stream escape?) (format stream \"SYM\"))
(print (format #f \"~a ~a ~a ~a\" <integer> car size (make <deque>)))
(print 'x)"
  "\"{the class <integer>} {method car} {the generic function size} {<deque>}\"
SYM
")
 ;; A program's methods on current-element, make and initialize do not
 ;; change how the library writes to its own string streams and reads
 ;; and prints its own strings and vectors (Bugs02 B10, Bugs08 C14)
 (string-streams-ignore-programs-methods
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define inits 0)
(define-method current-element ((s <byte-string>) (i <integer>)) #\\e)
(define-method current-element ((s <simple-object-vector>) (i <integer>)) 'e)
(define-method make ((c (singleton <stretchy-vector>)) #rest r) 'mine)
(define-method initialize ((s <stream>) #rest r) (set! inits (+ inits 1)) (next-method))
(define-method initialize ((v <vector>) #rest r) (set! inits (+ inits 1)) (next-method))
(print (list (format #f \"abc\") (format #f \"~a\" 12) (try (method () (error \"boom ~a\" 1)))))
(print (list (concatenate \"ab\" \"cd\") (as-uppercase \"ab\") (as-lowercase \"AB\") (vector 1 \"a\")))
(print (list (as-uppercase (as <unicode-string> \"aλ\")) (format #f \"~s\" \"q\\\"\")))
(print (list inits (make <stretchy-vector>)))"
  "(\"abc\" \"12\" \"ERR: boom 1\")
(\"abcd\" \"AB\" \"ab\" #(1 \"a\"))
(\"AΛ\" \"\\\"q\\\\\\\"\\\"\")
(0 mine)
")
 ;; stream-contents copies the characters straight into one string, a
 ;; byte string unless one is wide: so large output fits (Bugs08 C13)
 (stream-contents-large-and-wide
  "(define s (make <string-stream>))
(define chunk (make <string> size: 1000000 fill: #\\a))
(dotimes (i 4) (display chunk stream: s))
(define c (stream-contents s))
(print (list (size c) (instance? c <byte-string>) (element c 3999999)))
(print (size (format #f \"~a\" (make <vector> size: 1000000 fill: 1))))
(define w (make <string-stream>))
(display \"ab\" stream: w) (display (as <character> 955) stream: w) (display \"cd\" stream: w)
(define wc (stream-contents w))
(print (list wc (size wc) (instance? wc <unicode-string>) (stream-contents (make <string-stream>))))"
  "(4000000 #t #\\a)
2000002
(\"abλcd\" 5 #t \"\")
")
 ;; The intersection of unbounded ranges
 (range-intersections
  "(define first5 (method (r) (as <list> (copy-sequence r end: 5))))
   (print (first5 (intersection (range from: 0 by: 4) (range from: 2 by: 6))))
   (print (empty? (intersection (range from: 1 by: 2) (range from: 0 by: 2))))
   (print (first5 (intersection (range from: 10 by: -3) (range from: 20 by: -5))))
   (print (as <list> (intersection (range from: 0 by: 2) (range from: 10 by: -3))))
   (print (first5 (intersection (range from: 1/2 by: 1/2) (range from: 0 by: 1/3))))
   (print (first5 (intersection (range from: 100 by: 7) (range from: 3 by: 5))))"
  "(8 20 32 44 56)
#t
(10 -5 -20 -35 -50)
(4 10)
(1 2 3 4 5)
(128 163 198 233 268)
")
 ;; pp: as print, laid out over lines of 79 columns; an array prints as
 ;; <array> and its elements.  The Common Lisp implementation prints the same.
 (pretty-printing
  "(pp '(define-method foo ((x <integer>))
          (bind ((y (* x x)) (z (+ x x x x x x x x x x x x x x x x x x x x)))
            (list y z y z y z y z y z y z y z y z y z))))
   (pp '(foo: aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb ccccccccc))
   (pp (vector '(aaaaaaaaaaaaaaaaaaaa bbbbbbbbbbbbbbbbbbbbbbbbbbb) '(cccccccccccccccccccccccccccc dddddddddddddddddddddddddd eeeeeeeeeee) 3))
   (pp '(a \"b\" 'c))
   (print (make <array> dimensions: '(2 2) fill: 0))"
  "(define-method foo ((x <integer>))
  (bind ((y (* x x)) (z (+ x x x x x x x x x x x x x x x x x x x x)))
    (list y z y z y z y z y z y z y z y z y z)))
(foo:
 aaaaaaaaaaaaaaaaaaaaaaaaaaaaaa
 bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb
 ccccccccc)
#((aaaaaaaaaaaaaaaaaaaa bbbbbbbbbbbbbbbbbbbbbbbbbbb)
  (cccccccccccccccccccccccccccc dddddddddddddddddddddddddd eeeeeeeeeee)
  3)
(a \"b\" (quote c))
{<array> 0 0 0 0}
")

 ;; Keys that are sequences of symbols, strings and characters, whose
 ;; hashes are large: hashing them must not overflow.
 (table-sequence-keys
  "(define t (make <table>))
   (set! (element t (list 'x 'y)) 1)
   (set! (element t (list \"ab\" #\\c 'zz 'yy 'xx 'ww 'vv 'uu 'tt)) 2)
   (set! (element t (vector 'p 'q 'r)) 3)
   (print (list (element t (list 'x 'y))
                (element t (list \"ab\" #\\c 'zz 'yy 'xx 'ww 'vv 'uu 'tt))
                (element t (vector 'p 'q 'r))))"
  "(1 2 3)
")

 ;; Chapter 12, "Collection Alignment": collections that are not all
 ;; sequences are aligned by their common keys, compared with =, so that
 ;; the keys of arrays, and of tables keyed by lists or strings, match.
 ;; Mapping into a table stores each result under its key.
 (aligned-keys
  "(define a (make <array> dimensions: '(2 2) fill: 1))
   (define b (make <array> dimensions: '(2 2) fill: 10))
   (print (every? > a b))
   (print (any? < a b))
   (print (as <list> (map + a b)))
   (define n 0)
   (do (method (x y) (set! n (+ n x y))) a b)
   (print n)
   (define t1 (make <table>)) (define t2 (make <table>))
   (set! (element t1 (list 1)) 1) (set! (element t2 (list 1)) 2)
   (set! (element t1 \"k\") 10) (set! (element t2 \"k\") 20)
   (print (sort (as <list> (map + t1 t2))))
   (define t3 (make <table>))
   (map-into t3 + t1 t2)
   (print (list (element t3 (list 1) default: 'none) (element t3 \"k\" default: 'none)))
   (define t4 (make <table>))
   (set! (element t4 0) 'a) (set! (element t4 5) 'b)
   (print (sort (as <list> (map (method (x i) i) t4 (range from: 0)))))"
  "#f
#t
(11 11 11 11)
44
(3 30)
(3 30)
(0 5)
")

 ;; Text goes out as UTF-8, a byte string's characters beyond ASCII too;
 ;; a directive format does not know is written as it is.
 (text-output
  "(format #t \"~a|~s|~a~%\" \"café\" \"café\" #\\é)
   (print #\\é)
   (format #t \"[~X] [~Q]~%\")"
  "café|\"café\"|é
#\\é
[~X] [~Q]
")

 ;; In a condition's message, ~a writes a string's or a character's own
 ;; text, and ~s writes it as print does.
 (text-in-messages
  "(error \"x ~a ~a ~s ~s ~s\" (as <character> 955) (as <unicode-string> \"abc\") #\\é #\\newline \"q\\\"r\")"
  ""
  :error "x λ abc #\\é #\\newline \"q\\\"r\"")

 ;; A name with a ~ in it is not a directive.
 (tilde-in-names
  "(define-generic-function frob~a~s (x)) (frob~a~s 'q)"
  ""
  :error "no applicable method for frob~a~s")

 ;; Chapter 15: symbols and keywords whose names have characters beyond
 ;; Latin-1, and case ignored beyond ASCII -- but only between the cases
 ;; of a pair, so the Kelvin sign is not a K.
 (unicode-names
  "(format #t \"~s ~s~%\" 'λ (as <string> 'λ))
   (print (list 'café 'Straße λ: (as <keyword> \"ζeta\")))
   (define-class <ζ> (<object>))
   (print <ζ>)
   (print (make <ζ>))
   (define-generic-function ξ (x))
   (print ξ)
   (print (id? (as <symbol> \"É\") (as <symbol> \"é\")))
   (print (id? 'Ωmega 'ωMEGA))
   (print (id? (as <symbol> \"λ\") 'λ))
   (print (id? (as <symbol> \"K\") (as <symbol> \"K\")))
   (define λvar 7)
   (print (+ λvar 1))
   (ξ 1)"
  "λ \"λ\"
(café Straße λ: ζeta:)
{the class <ζ>}
{instance of <ζ>}
{the generic function ξ}
#t
#t
#t
#f
8
"
  :error "no applicable method for ξ")

 ;; Chapter 16: as-uppercase and as-lowercase change a character between
 ;; the two cases of a pair that map to each other, as Common Lisp's
 ;; char-upcase and char-downcase do: not the micro sign, the dotless i,
 ;; the long s, the final sigma, the Ohm or the Kelvin sign.
 (character-case
  "(define codes '(65 97 201 233 255 376 181 305 383 962 963 931 453 452 454 7838 223 8486 8490 304 65313))
   (for-each ((c codes)) ()
     (bind ((ch (as <character> c)))
       (format #t \"~d ~d ~d~%\" c (as <integer> (as-uppercase ch)) (as <integer> (as-lowercase ch)))))"
  "65 65 97
97 65 97
201 201 233
233 201 233
255 376 255
376 376 255
181 181 181
305 305 305
383 383 383
962 962 962
963 931 963
931 931 963
453 452 454
452 452 454
454 452 454
7838 7838 7838
223 223 223
8486 8486 8486
8490 8490 8490
304 304 304
65313 65313 65345
")

 ;; Floats print with the fewest digits that read back, in fixed notation
 ;; from 1e-5 up to 1e16, and with an exponent outside; a single-float as
 ;; a single-float's digits; a tie between two shortest goes up.
 (float-printing
  "(for-each ((x (list 1.2345678901234567e-5 0.012345678901234568 12345678901234568.0
                       (as <single-float> 1.2345678e10) 0.0 -0.0 1.0 -1.5 0.1 100.0 1.0e16
                       1.0e-5 9.99e-6 123.456 1.0e21 1.5e-7 1.7976931348623157e308
                       1.5s0 -0.0s0 0.1s0 1.0s10 3.4028235s38 12345.678s0 1.0s-5
                       0.0025 6.02214076e23 1125899906842624.25 1228074218604401.25)))
             ()
     (print x))"
  "0.000012345678901234568
0.012345678901234568
1.2345678901234568e16
12345678000.0s0
0.0
-0.0
1.0
-1.5
0.1
100.0
1.0e16
0.00001
9.99e-6
123.456
1.0e21
1.5e-7
1.7976931348623157e308
1.5s0
-0.0s0
0.1s0
10000000000.0s0
3.4028235s38
12345.678s0
1.0s-5
0.0025
6.02214076e23
1125899906842624.3
1228074218604401.3
")
 ;; The fewest digits that read back may round the wrong way: of the two
 ;; numbers with that many digits nearest the float, only the farther may
 ;; read back as it.
 (float-printing-farther-neighbor
  "(print (for ((d 1.0s0 (* d 2)) (i 0 (+ i 1))) ((= i 87) d)))
(print 1.5474251s26)
(print (= 1.5474251s26 (for ((d 1.0s0 (* d 2)) (i 0 (+ i 1))) ((= i 87) d))))"
  "1.5474251s26
1.5474251s26
#t
")

 ;; Chapter 14: rationalize, as Common Lisp's: the simplest rational
 ;; within the float's precision.
 (rationalize
  "(for-each ((x (list 0.5 0.1 -0.1 0.3333333333333333 831.1704033985734 1.5s0 0.1s0 3.14159s0
                       2.0 -7.0 1.0e10 4.611686018427387e18 1.0e-10 123.456 0.0 1.0e-15
                       2.718281828459045)))
             ()
     (print (rationalize x)))"
  "1/2
1/10
-1/10
1/3
3927118909/4724806
3/2
1/10
9563/3044
2
-7
10000000000
4611686018427386880
1/10000000000
15432/125
0
1/1000000000000000
268876667/98914198
")

 ;; Beyond 63 bits, an error, not a wrong answer
 (rationalize-overflow
  "(print (rationalize 4.611686018427387904e18))"
  ""
  :error "integer overflow"
  :compiler-only t)

 (rationalize-overflow-small
  "(print (rationalize 1.0e-20))"
  ""
  :error "integer overflow"
  :compiler-only t)

 ;; Chapter 14, float contagion as in Common Lisp: a rational is converted
 ;; to the float's format, rounded once, and the operation is done in that
 ;; format.  floor/ and the rest divide in it, and take the remainder by
 ;; the same contagion.
 (float-contagion
  "(print (- 1/3 1.0s0))
   (print (+ 1.0s0 16777217))
   (print (+ 2/3 0.5s0))
   (print (as <double-float> (/ (+ (ash 1 61) 255) (- (ash 1 61) 1))))
   (print (as <single-float> (+ (ash 1 60) (ash 1 36) 1)))
   (print (as <single-float> 1/3))
   (print (/ 2/3 3.0s0))
   (bind ((q r (floor/ 7/3 0.5s0))) (print (list q r)))
   (bind ((q r (floor/ -0.0 1))) (print (list q r)))
   (bind ((q r (round/ 2.5 1))) (print (list q r)))
   (bind ((q r (truncate/ -7.5s0 2))) (print (list q r)))
   (print (modulo 7/3 0.5s0))"
  "-0.6666666s0
16777216.0s0
1.1666667s0
1.0000000000000002
1.1529216s18
0.33333334s0
0.22222222s0
(4 0.33333325s0)
(0 -0.0)
(2 0.5)
(-3 -1.5s0)
0.33333325s0
")

 ;; The remainder of the least integer by -1 fits although the quotient
 ;; does not, called through the library as well as inline (Bugs07 C11).
 (remainder-of-least-integer-by-minus-one
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
   (define m -4611686018427387904)
   (print (list (modulo m -1) (remainder m -1)))
   (print (try (method () (map modulo (list m) '(-1)))))
   (print (try (method () (map remainder (list m) '(-1)))))
   (print (try (method () (apply modulo (list m -1)))))
   (print (try (method () (floor/ m -1))))"
  "(0 0)
(0)
(0)
0
\"ERR: integer overflow (integers are 63 bits)\"
"
  :compiler-only t)

 ;; A float divided by an exact number: the remainder takes the divisor
 ;; times the quotient exactly, however large, and rounds it once to the
 ;; float's format; only a quotient answered must fit in 63 bits.
 (float-remainder-past-63-bits
  "(bind ((q r (floor/ 5.0e18 3))) (print (list q r)))
   (bind ((q r (truncate/ 1.0e10 2305843009213693951/2305843009213693952))) (print (list q r)))
   (print (list (modulo 1.0e30 7.0) (modulo 5.0e18 3) (remainder 1.0s19 3) (modulo -1.0e19 3)))
   (print (list (modulo 1.0e19 1/3) (modulo 1.0e300 7) (remainder -1.0e200 1/7)))
   (print (list (modulo 1.0e25 4611686018427387901/3) (modulo 1.2345678901234567e22 1234567891011)))
   (print (list (modulo 9.87654321e17 123456789/1024) (modulo 1.0l0 1/3)))"
  "(1666666666666666752 0.0)
(10000000000 0.0)
(0.0 0.0 0.0s0 0.0)
(0.0 0.0 0.0)
(5.366930574042726e16 1001111158784.0)
(72448.0 0.0l0)
")

 ;; integral?, numerator and denominator of floats beyond 63-bit integers
 (large-floats
  "(print (integral? 1.0e20))
   (print (integral? 2.5))
   (print (integral? -4503599627370495.5))
   (print (integral? 1.0e300))
   (print (numerator 1.0e20))
   (print (denominator 1.0e20))
   (print (numerator 1.0s30))
   (print (denominator 0.75s0))
   (print (handler-case (denominator 1.0e-310) ((<error>) 'error)))"
  "#t
#f
#f
#t
1.0e20
1.0
1.0s30
4.0s0
error
")
 ;; The largest floats too, whose doubles overflow
 (top-binade-floats
  "(print (list (integral? 1.0e308) (integral? 1.7976931348623157e308)
                (integral? -1.7976931348623157e308) (integral? 3.4028235s38)))
   (print (list (numerator 3.0s38) (numerator 1.0e308) (denominator 1.0e308)))
   (print (member? 1.0e308 (range from: 0)))
   (print (member? 1.0e308 (range from: 0.0)))"
  "(#t #t #t #t)
(3.0s38 1.0e308 1.0)
#f
#f
")

 ;; A size whose bytes wrap around is an error, not a write past the end
 (huge-unicode-string
  "(print (handler-case (make <unicode-string> size: 4611686018427387903 fill: #\\a)
            ((<error>) 'error)))
   (print (size (make <unicode-string> size: 3 fill: #\\a)))"
  "error
3
"
  :compiler-only t)

 ;; Chapter 15's example: a symbol keeps the case it was first spelled
 ;; in, by as or by the program -- a form spells its symbols when it is
 ;; read, after the forms before it have run.
 (symbol-first-spelling
  "(print (as <symbol> \"foo\"))
   (print (id? 'FOO (as <symbol> \"Foo\")))
   (print 'Foo)
   (print (as <keyword> \"foo\"))
   (define Bar 1)
   (print (as <symbol> \"BAR\"))
   (define-method g () 'BAZ)
   (print (as <symbol> \"baz\"))
   (print (as <symbol> \"quux\"))
   (print 'QUUX)
   (print (as <keyword> \"Zip\"))
   (print zip:)"
  "foo
#t
foo
foo:
Bar
BAZ
quux
quux
Zip:
Zip:
")

 ;; Chapter 9: collections of the same size whose keys differ are not =
 (collection-equality
  "(define x (make <table>)) (define y (make <table>))
   (set! (element x 1) 'a) (set! (element y 2) 'a)
   (print (= x y))
   (set! (element y 1) 'a) (set! (element x 2) 'a)
   (print (= x y))
   (define a1 (make <array> dimensions: '(2 2) fill: 0))
   (define a2 (make <array> dimensions: '(2 2) fill: 0))
   (print (= a1 a2))
   (set! (aref a2 1 1) 5)
   (print (= a1 a2))
   (print (= a1 (make <array> dimensions: '(1 4) fill: 0)))"
  "#f
#t
#t
#f
#f
")

 ;; Chapter 9: objects that are = hash alike -- a string and a vector of
 ;; its characters, "" and (), tables made in different orders, equal
 ;; arrays, a range and a list of its elements.
 (hash-agrees-with-equal
  "(define t (make <table>))
   (set! (element t \"a\") 1)
   (print (element t (vector #\\a) default: 'none))
   (print (element t (list #\\a) default: 'none))
   (set! (element t \"\") 2)
   (print (element t '() default: 'none))
   (define t1 (make <table>)) (set! (element t1 'x) 1) (set! (element t1 'y) 2)
   (define t2 (make <table>)) (set! (element t2 'y) 2) (set! (element t2 'x) 1)
   (set! (element t t1) 3)
   (print (element t t2 default: 'none))
   (set! (element t (make <array> dimensions: '(2 2) fill: 7)) 4)
   (print (element t (make <array> dimensions: '(2 2) fill: 7) default: 'none))
   (set! (element t (range from: 0 up-to: 3)) 5)
   (print (element t (list 0 1 2) default: 'none))
   (set! (element t (range from: 3)) 6)
   (print (element t (range from: 3) default: 'none))
   (print (= (=hash \"ab\") (=hash (vector #\\a #\\b))))"
  "1
1
2
3
4
5
6
#t
")

 ;; The intersection of ranges of floats tries only the first's elements
 ;; near a bounded second, found without a quotient that could overflow,
 ;; and keeps no list of them: it ends at once whatever the first's size
 ;; (chapter 12; Bugs10 B2).
 (float-range-intersection-near-the-second
  "(print (intersection (range from: 0.5 size: 10000000000) (range from: 2.5 size: 1)))
(print (intersection (range from: 2.5 size: 1) (range from: 0.5 size: 10000000000)))
(print (intersection (range from: 0.5 by: -0.25 size: 10000000000) (range from: -3.0 by: 0.5 size: 4)))
(print (intersection (range from: 0.0 by: 1e-300 size: 3) (range from: 1e300 size: 2)))
(print (intersection (range from: 0.0 by: 1.0 size: 10) (range from: 9.0 by: -1.0 size: 3)))
(print (intersection (range from: 0.0 by: 1.0 size: 10) (range from: 2.0 by: 3 size: 5)))
(print (intersection (range from: 0.0 by: 1.0 size: 10) (range from: 1.0 size: 0)))
(print (intersection (range from: 0.0 by: 0.5 size: 20) (range from: 1.0 up-to: 3.0 by: 0.25)))"
  "{range 2.5 by 1 size 1}
{range 2.5 by 1 size 1}
{range -1.5 by -0.5 size 4}
{range 0 by 1 size 0}
{range 7.0 by 1.0 size 3}
{range 2.0 by 3.0 size 3}
{range 0 by 1 size 0}
{range 1.0 by 0.5 size 4}
")
 ;; And only the first's elements next to each of the second's, if the
 ;; second has few elements far apart: it ends at once however many of
 ;; the first lie between the second's ends (Bugs11 B1).
 (float-range-intersection-with-few-far-apart
  "(print (intersection (range from: 0 size: 100000000000000) (range from: 0.0 by: 1.0e12 size: 2) test: =))
(print (intersection (range from: 0) (range from: 0.0 by: 1.0e14 size: 2) test: =))
(print (intersection (range from: 0 size: 100000000000000) (range from: 0.0 by: 1.0e12 size: 2)))
(print (intersection (range from: 0 size: 100000000000000) (range from: 5.0e12 by: -1.0e12 size: 4) test: =))
(print (intersection (range from: 100000000000000 by: -1) (range from: 0.0 by: 2.5e11 size: 9) test: =))
(print (intersection (range from: 0 size: 100000000000000) (range from: 0.5 by: 1.0e12 size: 3) test: =))
(print (intersection (range from: 0.0 by: 0.5 size: 100000000000) (range from: 1 by: 1000000 size: 5) test: =))
(print (intersection (range from: 0.0 by: 0.5 size: 100000000000) (range from: 1.0 by: 1000000.0 size: 5)))
(print (intersection (range from: 0 size: 1000) (range from: 3.0 by: 100.0 size: 4) test: =))"
  "{range 0 by 1000000000000 size 2}
{range 0 by 100000000000000 size 2}
{range 0 by 1 size 0}
{range 2000000000000 by 1000000000000 size 4}
{range 2000000000000 by -250000000000 size 9}
{range 0 by 1 size 0}
{range 1.0 by 1000000.0 size 5}
{range 1.0 by 1000000.0 size 5}
{range 3 by 100 size 4}
")
 ;; member?, intersection and add-new on a range with test: = call the
 ;; program's =, its binary= methods included, on the value and the
 ;; element the range's arithmetic finds (Bugs11 L4)
 (range-membership-by-the-programs-equal
  "(define-method binary= ((a <integer>) (b <float>)) #f)
(define-method binary= ((a <float>) (b <integer>)) #f)
(print (list (member? 2 (list 2.0) test: =)
             (member? 2 (range from: 1.0 size: 3) test: =)
             (member? 2.0 (range from: 0 size: 5) test: =)
             (member? 1 (range from: 1.0 by: 0 size: 3) test: =)
             (member? 2.0 (range from: 1.0 size: 3) test: =)
             (member? 2 (range from: 0 size: 5) test: =)
             (member? 1/2 (range from: 0 by: 1/2 size: 5) test: =)
             (member? 0.5 (range from: 0 by: 1/2 size: 5) test: =)))
(print (intersection (range from: 0 size: 4) (range from: 0.0 size: 2) test: =))
(print (intersection (range from: 1 by: 0 size: 4) (range from: 0.0 size: 2) test: =))
(print (intersection (range from: 0.0 size: 4) (range from: 1.0 size: 2) test: =))
(print (handler-case (add-new (range from: 0.0) 1 test: =) ((<error> condition: c) (format #f \"~a\" c))))
(print (add-new (range from: 0.0 size: 2) 1.0 test: =))"
  "(#f #f #f #f #t #t #t #t)
{range 0 by 1 size 0}
{range 0 by 1 size 0}
{range 1.0 by 1 size 2}
\"add: the range is unbounded\"
{range 0.0 by 1 size 2}
")
 ;; The intersection with a bounded range whose step is an
 ;; <extended-float> (Bugs11 L5)
 (range-intersection-with-an-extended-float-step
  "(define x1 (as <extended-float> 1))
(define xm (as <extended-float> -1))
(print (intersection (range from: 0 size: 5) (range from: 0.0 by: x1 size: 3) test: =))
(print (intersection (range from: 0) (range from: 0.0 by: x1 size: 3) test: =))
(print (intersection (range from: 0.0 by: x1 size: 3) (range from: 0 size: 5) test: =))
(print (intersection (range from: 0 size: 5) (range from: 3.0 by: xm size: 3) test: =))
(print (intersection (range from: 10 by: -1) (range from: 3.0 by: xm size: 3) test: =))
(print (intersection (range from: x1 size: 4) (range from: (as <extended-float> 2) by: x1 size: 4)))
(print (intersection (range from: 0 size: 100000) (range from: 0.0 by: (as <extended-float> 1000) size: 3) test: =))"
  "{range 0 by 1 size 3}
{range 0 by 1 size 3}
{range 0.0l0 by 1.0l0 size 3}
{range 1 by 1 size 3}
{range 3 by -1 size 3}
{range 2.0l0 by 1 size 3}
{range 0 by 1000 size 3}
")
 ;; Chapter 12 and design note 18: member? on a range tests with id?
 ;; unless given a test, and terminates on an unbounded range with id? or
 ;; =; intersection of ranges is a range, run the way the first runs, of
 ;; the points both share; any other test intersects them as sequences.
 (range-membership
  "(print (member? 1.0 (range from: 0 up-to: 10)))
   (print (member? 1.0 (range from: 0 up-to: 10) test: =))
   (print (member? 4 (range from: 0) test: id?))
   (print (member? 4 (range from: 0)))
   (print (member? 1/2 (range from: 0 by: 1/4)))
   (print (member? 0.5 (range from: 0.0 by: 0.25 size: 4)))
   (print (member? 'a (range from: 0)))
   (print (member? 3 (range from: 0 by: 0 size: 2)))
   (print (member? 0 (range from: 0 by: 0 size: 2)))
   (print (member? 7 (range from: 10 by: -1 size: 5)))
   (print (member? 4 (range from: 0 up-to: 10) test: (method (a b) (= a (* 2 b)))))
   (print (intersection (range from: -5 up-to: 10) (range from: 1.0 up-to: 15.0)))
   (print (intersection (range from: -5 up-to: 10) (range from: 1 up-to: 15)))
   (print (intersection (range from: 0 by: 2) (range from: 0 by: 3)))
   (print (intersection (range from: 0 by: 2 size: 10) (range from: 0 by: 3)))
   (print (intersection (range from: 20 by: -2) (range from: 0 by: 3 size: 10)))
   (print (intersection (range from: 0 up-to: 10) (range from: 0 up-to: 10) test: =))
   (print (intersection (range from: 0 up-to: 5) (range from: 0.0 up-to: 5.0) test: =))
   (print (intersection (range from: 5 by: 0 size: 3) (range from: 0 up-to: 10)))
   (print (intersection (range from: 0 up-to: 10) (range from: 5 by: 0 size: 3)))
   (print (intersection (range from: 0 by: 2 size: 3) (range from: 4 by: 3 size: 3)))
   (print (intersection (range from: 0 by: 1/2) (range from: 1/3 by: 1/3 size: 20)))
   (print (intersection (range from: 10 by: -3) (range from: 0 by: 2)))
   (print (intersection (range from: 0 by: 2) (range from: 1 by: 2)))
   (print (intersection (range from: 0.0 up-to: 3.0) (range from: 1.0 up-to: 5.0)))
   (print (as <list> (intersection (range from: 0 up-to: 10) (range from: 0 up-to: 10) test: (method (a b) (= a (* 2 b))))))"
  "#f
#t
#t
#t
#t
#t
#f
#f
#t
#t
#t
{range 0 by 1 size 0}
{range 1 by 1 size 9}
{range 0 by 6}
{range 0 by 6 size 4}
{range 18 by -6 size 4}
{range 0 by 1 size 10}
{range 0 by 1 size 5}
{range 5 by 0 size 3}
{range 5 by 1 size 1}
{range 4 by 6 size 1}
{range 1 by 1 size 6}
{range 10 by -6 size 2}
{range 0 by 1 size 0}
{range 1.0 by 1 size 2}
(0 2 4 6 8)
")

 ;; The same near the 63-bit limit: a range of integers is sized, searched
 ;; and intersected exactly, whatever the distances between its bounds and
 ;; the numbers asked of it, when the answer fits.
 (range-arithmetic-near-63-bits
  "(define r (range from: 4611686018427387900 size: 3))
   (print (list (member? -7 r) (member? 1/3 r) (member? 4611686018427387902 r)
                (member? 4611686018427387903 r) (member? 4611686018427387902.0 r test: =)))
   (print (list (member? 4611686018427387903 (range from: -1 by: -1))
                (member? 4611686018427387902 (range from: -4611686018427387904 by: 2))
                (member? 4611686018427387902 (range from: -4611686018427387904 by: 1 size: 5))))
   (print (intersection r (range from: -10 size: 3)))
   (print (list (size (range from: -4611686018427387904 up-to: 4611686018427387903 by: 4611686018427387903))
                (size (range from: -4611686018427387904 through: 4611686018427387903 by: 4611686018427387903))
                (size (range from: 4611686018427387903 through: -4611686018427387904 by: -3))
                (size (range from: 4611686018427387903 up-to: -4611686018427387904 by: 3))))
   (print (intersection (range from: -4611686018427387904 by: 3) (range from: 4611686018427387800 by: 2)))
   (print (intersection (range from: 4611686018427387900 by: -7) (range from: -4611686018427387900 by: 5 size: 10)))
   (print (intersection (range from: 4611686018427387903 by: 1) (range from: 4611686018427387903 by: -2 size: 3)))
   (print (intersection (range from: 4611686018427387900 by: 1 size: 4) (range from: 4611686018427387902 by: 1)))"
  "(#f #f #t #f #f)
(#f #t #f)
{range 0 by 1 size 0}
(3 3 3074457345618258603 0)
{range 4611686018427387800 by 6}
{range -4611686018427387865 by -35 size 2}
{range 4611686018427387903 by 2 size 1}
{range 4611686018427387902 by 1 size 2}
")
 ;; Intersection of ranges terminates when one is unbounded (chapter 12),
 ;; floats among them too: an unbounded first range is searched only
 ;; near the second's elements.
 (range-intersection-one-unbounded
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-method show (r) (if (instance? r <range>) (as <list> r) r))
(print (try (method () (show (intersection (range from: 0 by: 1 size: 3) (range from: 0.0 by: 0.5) test: =)))))
(print (try (method () (show (intersection (range from: 0.0 by: 0.5) (range from: 0 by: 1 size: 3) test: =)))))
(print (try (method () (show (intersection (range from: 0.0 by: 0.5) (range from: 0.0 by: 1.0 size: 3))))))
(print (try (method () (show (intersection (range from: 10.0 by: -0.25) (range from: 3 by: 1 size: 4) test: =)))))
(print (try (method () (show (intersection (range from: 0) (range from: 0.0 by: 0.5 size: 7) test: =)))))
(print (try (method () (show (intersection (range from: 0.0 by: 0.5) (range from: -5 by: 1 size: 3) test: =)))))
(print (try (method () (show (intersection (range from: 0.0 by: 0.5) (range from: 1.0e30 by: 1.0 size: 3))))))
(print (try (method () (show (intersection (range from: 0.1 by: 0.1) (range from: 0.3 by: 0.1 size: 3))))))
(print (try (method () (show (intersection (range from: 0.0 by: 0.5) (range from: 0.0 by: 0.75))))))
(print (try (method () (show (intersection (range from: 0.0 by: 0.5) (range from: 2.0 by: 0.0 size: 3))))))
(print (as <list> (intersection (range from: 0.0l0 by: 0.5l0) (range from: 0 by: 1 size: 3) test: =)))
(print (as <list> (intersection (range from: 0.0s0 by: 0.5s0) (range from: 0 by: 1 size: 3) test: =)))
(print (as <list> (intersection (range from: 1/2 by: 1/2) (range from: 0.0 by: 0.5 size: 4) test: =)))"
  "(0 1 2)
(0.0 1.0 2.0)
(0.0 1.0 2.0)
(6.0 5.0 4.0 3.0)
(0 1 2 3)
()
()
(0.4 0.5)
\"ERR: intersection: unbounded ranges of floats: {range 0.0 by 0.5} {range 0.0 by 0.75}\"
(2.0)
(0.0l0 1.0l0 2.0l0)
(0.0s0 1.0s0 2.0s0)
(1/2 1 3/2)
")
 ;; concatenate and concatenate-as signal an error for an unbounded
 ;; range, wherever it comes among the arguments
 (concatenate-unbounded-range
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define u (range from: 0))
(print (try (method () (concatenate u '(1)))))
(print (try (method () (concatenate '(1) u))))
(print (try (method () (concatenate '(1) '(2) u))))
(print (try (method () (concatenate (vector 1) u))))
(print (try (method () (concatenate \"ab\" u))))
(print (try (method () (concatenate (make <deque>) u))))
(print (try (method () (concatenate (make <stretchy-vector>) u))))
(print (try (method () (concatenate (range from: 1 size: 2) u))))
(print (try (method () (concatenate-as <list> '(1) u))))
(print (try (method () (concatenate-as <vector> u))))
(print (concatenate '(1) (range from: 2 size: 2) (vector 4)))
(print (concatenate-as <list> (range from: 0 size: 2) \"ab\"))
(print (try (method () (concatenate (as <unicode-string> \"ab\") u))))
(define-class <my-str> (<string>) (chars init-value: \"xy\"))
(define-method size ((s <my-str>)) 2)
(define-method initial-state ((s <my-str>)) 0)
(define-method next-state ((s <my-str>) i) (if (< i 1) (+ i 1) #f))
(define-method current-element ((s <my-str>) i) (element (chars s) i))
(print (try (method () (concatenate (make <my-str>) u))))"
  "\"ERR: concatenate: the range is unbounded\"
\"ERR: concatenate: the range is unbounded\"
\"ERR: concatenate: the range is unbounded\"
\"ERR: concatenate: the range is unbounded\"
\"ERR: concatenate: the range is unbounded\"
\"ERR: concatenate: the range is unbounded\"
\"ERR: concatenate: the range is unbounded\"
\"ERR: concatenate: the range is unbounded\"
\"ERR: concatenate-as: the range is unbounded\"
\"ERR: concatenate-as: the range is unbounded\"
(1 2 3 4)
(0 1 #\\a #\\b)
\"ERR: concatenate: the range is unbounded\"
\"ERR: concatenate: the range is unbounded\"
")
 ;; sort and sort! of an unbounded range are as's error (Bugs06 B1)
 (sort-unbounded-range
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define u (range from: 1))
(print (try (method () (sort u))))
(print (try (method () (sort! u))))
(print (try (method () (sort u test: >))))
(print (sort (range from: 3 size: 3 by: -1)))"
  "\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
(1 2 3)
")
 ;; add-new and add-new! of an unbounded range are add's error, unless the
 ;; element is a member, which id? and = can tell (Bugs06 B2)
 (add-new-unbounded-range
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define u (range from: 1))
(print (try (method () (add-new u 0))))
(print (try (method () (add-new! u 0))))
(print (id? (add-new u 5) u))
(print (id? (add-new! u 7 test: =) u))
(print (try (method () (add-new u 1.5 test: =))))
(print (try (method () (add-new u 5 test: (method (a b) (= a b))))))
(print (add-new (range from: 1 size: 3) 0))"
  "\"ERR: add: the range is unbounded\"
\"ERR: add: the range is unbounded\"
#t
#t
\"ERR: add: the range is unbounded\"
\"ERR: add: the range is unbounded\"
(0 1 2 3)
")
 ;; make <array> refuses an unbounded range as dimensions: (Bugs06 B3)
 (make-array-unbounded-range
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define u (range from: 1))
(print (try (method () (make <array> dimensions: u))))
(print (dimensions (make <array> dimensions: (range from: 2 size: 2))))
(print (try (method () (make <array> dimensions: '(2 -1)))))"
  "\"ERR: as: the range is unbounded\"
(2 3)
\"ERR: make: the dimensions of an <array> are not non-negative integers: (2 -1)\"
")
 ;; So do apply, and as to <mutable-sequence>, <empty-list> or a
 ;; program's own sequence class (Bugs06 L2)
 (apply-and-as-unbounded-range
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define u (range from: 1))
(define-class <my-seq> (<mutable-sequence>))
(print (try (method () (apply list u))))
(print (try (method () (apply + 1 2 u))))
(print (try (method () (as <mutable-sequence> u))))
(print (try (method () (as <empty-list> u))))
(print (try (method () (as <my-seq> u))))
(print (apply list 0 (range from: 1 size: 3)))"
  "\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
(0 1 2 3)
")

 ;; A collection of numbers in steps as a range
 (as-range
  "(print (as <range> '(1 3 5)))
   (print (as <range> (vector 2.0 2.5)))
   (print (as <range> '()))
   (print (as <range> '(4)))"
  "{range 1 by 2 size 3}
{range 2.0 by 0.5 size 2}
{range 0 by 1 size 0}
{range 4 by 1 size 1}
")

 ;; The intersection of a sequence and an unbounded range ends
 (intersection-with-unbounded-range
  "(print (intersection '(1 -9) (range from: 0)))
   (print (intersection '(1 -9 4) (range from: 10 by: -3)))
   (print (intersection '(1 2 3) '(2.0 3) test: =))"
  "(1)
(1 4)
(2 3)
")

 ;; Chapter 12: concatenate-as needs a subclass of <mutable-sequence>
 (concatenate-as-class
  "(print (handler-case (concatenate-as <table> '(a b c)) ((<error>) 'error)))
   (print (handler-case (concatenate-as <range> '(1 2)) ((<error>) 'error)))
   (print (concatenate-as <string> '(#\\n #\\o #\\n) '(#\\f #\\a #\\t)))
   (print (concatenate-as <vector> '(0 1 2) '(3 4 5) '(6 7 8)))
   (print (concatenate-as <list> #(1) '(2)))
   (print (concatenate-as <deque> #(1) '(2)))"
  "error
error
\"nonfat\"
#(0 1 2 3 4 5 6 7 8)
(1 2)
{<deque> 1 2}
")

 ;; A deque's or stretchy vector's size: must be a non-negative integer
 (stretchy-sizes
  "(print (handler-case (make <deque> size: -1) ((<error>) 'error)))
   (print (handler-case (make <stretchy-vector> size: -1) ((<error>) 'error)))
   (print (handler-case (make <deque> size: 1.5) ((<error>) 'error)))
   (print (handler-case (make <stretchy-vector> size: 'a) ((<error>) 'error)))
   (print (make <deque> size: 2 fill: 'x))
   (print (make <stretchy-vector> size: 0))"
  "error
error
error
error
{<deque> x x}
{<stretchy-vector>}
")

 ;; copy-sequence of a range: start: and end: are indexes within it
 (range-copy-bounds
  "(define r (range from: 0 up-to: 5))
   (print (handler-case (copy-sequence r end: 10) ((<error>) 'error)))
   (print (handler-case (copy-sequence r start: -1) ((<error>) 'error)))
   (print (handler-case (copy-sequence r start: 6) ((<error>) 'error)))
   (print (handler-case (copy-sequence r start: 3 end: 2) ((<error>) 'error)))
   (print (copy-sequence r start: 5))
   (print (copy-sequence r start: 1 end: 3))
   (print (copy-sequence r end: 5))
   (print (copy-sequence (range from: 0) start: 2 end: 4))
   (print (copy-sequence (range from: 0) start: 2))"
  "error
error
error
error
{range 5 by 1 size 0}
{range 1 by 1 size 2}
{range 0 by 1 size 5}
{range 2 by 1 size 2}
{range 2 by 1}
")

 ;; replace-subsequence! with too little room changes nothing
 (replace-subsequence-room
  "(define v (vector 1 2 3))
   (print (handler-case (replace-subsequence! v '(a b c) start: 1) ((<error>) 'error)))
   (print v)
   (define phrase \"I hate oatmeal.\")
   (print (replace-subsequence! phrase \"like\" start: 2))
   (define w (vector 1 2 3 4))
   (print (replace-subsequence! w w start: 0))
   (print (replace-subsequence! (list 1 2 3) '() start: 3))"
  "error
#(1 2 3)
\"I like oatmeal.\"
#(1 2 3 4)
(1 2 3)
")

 ;; Chapter 12: a collection stable under iteration gives its keys in its
 ;; natural order; an array's key is a vector of its indexes.
 (key-sequence-order
  "(define a (make <array> dimensions: '(2 2) fill: 0))
   (print (key-sequence a))
   (define t (make <table>))
   (set! (element t 'only) 1)
   (print (key-sequence t))
   (print (element a (list 1 0)))
   (print (element a (vector 1 0)))
   (define b (make <array> dimensions: '(2 3) fill: 1))
   (print (key-sequence b))
   (print (as <list> (map + b b)))
   (do (method (k) (set! (element b k) (reduce + 0 k))) (key-sequence b))
   (print b)"
  "(#(0 0) #(0 1) #(1 0) #(1 1))
(only)
0
0
(#(0 0) #(0 1) #(0 2) #(1 0) #(1 1) #(1 2))
(2 2 2 2 2 2)
{<array> 0 1 2 1 2 3}
")

 ;; find-key calls its procedure once on each element it looks at
 (find-key-calls
  "(define calls 0)
   (define p (method (x) (set! calls (+ calls 1)) (= x 3)))
   (print (find-key '(1 2 3 4) p))
   (print calls)
   (set! calls 0)
   (print (find-key '(3 1 3 4 3) p skip: 1))
   (print calls)
   (set! calls 0)
   (print (find-key '(1 2) p failure: 'none))
   (print calls)
   (define flavors '(chocolate pistachio pumpkin))
   (print (find-key flavors (method (flavor) (id? flavor 'pistachio))))
   (define t (make <table>)) (set! (element t 'k) 3)
   (print (find-key t (method (v) (= v 3))))"
  "2
3
2
3
none
2
1
k
")

 ;; Chapter 14, as Common Lisp: a float result too large for its format is
 ;; an error, floating-point overflow, and so is an invalid operation;
 ;; inline arithmetic on doubles as well.
 (float-overflow
  "(define err (method (thunk) (handler-case (thunk) ((<error>) 'error))))
   (print (err (method () (* 1.0e308 10.0))))
   (print (err (method () (+ 1.0e308 1.0e308))))
   (print (err (method () (* 3.0s38 10.0s0))))
   (print (err (method () (expt 10.0 400))))
   (print (err (method () (expt 0.0 -1))))
   (print (err (method () (exp 1000.0))))
   (print (err (method () (as <single-float> 1.0e300))))
   (print (err (method () (/ 0.0 0.0))))
   (print (err (method () (/ 1.0 0.0))))
   (define-method dmul ((x <double-float>) (y <double-float>)) (* x y))
   (print (err (method () (dmul 1.0e200 1.0e200))))
   (print (* 1.0e-200 1.0e-200))
   (print (dmul 1.5 2.0))"
  "error
error
error
error
error
error
error
error
error
error
0.0
3.0
")

 ;; Chapter 9: a float and its negative zero are = but not id?; abs, as
 ;; Common Lisp's, makes -0.0 0.0.
 (negative-zero
  "(print (id? 0.0 -0.0))
   (print (id? 0.0 0.0))
   (print (id? -0.0 -0.0))
   (print (id? 1.5 1.5))
   (print (id? 0.0s0 -0.0s0))
   (print (= 0.0 -0.0))
   (define-method z ((x (singleton 0.0))) 'zero)
   (define-method z (x) 'other)
   (print (list (z 0.0) (z -0.0)))
   (print (list (abs -0.0) (abs 0.0) (abs -0.0s0) (abs -3) (abs 0) (abs -1/2) (abs -2.5)))
   (bind ((q r (floor/ -0.0 1))) (print (list q r)))
   (print (case -0.0 ((0.0) 'pos) ((-0.0) 'neg) (else: 'none)))
   (print (member? -0.0 (list 0.0)))"
  "#f
#t
#t
#t
#f
#t
(zero other)
(0.0 0.0 0.0s0 3 0 1/2 2.5)
(0 -0.0)
neg
#f
")

 ;; Chapter 10: function-arguments of a generic function made with make,
 ;; and of the predefined functions written in C
 (function-arguments-made
  "(define fa (method (f) (bind ((r rest keys (function-arguments f))) (list r rest keys))))
   (print (fa (make <generic-function> required: 2 rest?: #t)))
   (print (fa (make <generic-function> required: 1 key?: #t)))
   (print (fa (make <generic-function> required: 1 key?: '(a: b:))))
   (print (fa (make <generic-function> required: 1)))
   (for-each ((f (list id? not identity list cons car cdr vector values apply singleton)))
     () (print (fa f)))"
  "(2 #t #f)
(1 #f ())
(1 #f (a: b:))
(1 #f #f)
(2 #t #f)
(1 #f #f)
(1 #f #f)
(0 #t #f)
(2 #f #f)
(1 #f #f)
(1 #f #f)
(0 #t #f)
(0 #t #f)
(1 #t #f)
(1 #f #f)
")
 ;; A list given as key?: is the keys, which must be keywords; a method
 ;; can then be added (Bugs08 C6).
 (make-generic-function-key-list-checked
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-method fa (g) (bind ((#rest r (function-arguments g))) r))
(print (try (method () (make <generic-function> required: 1 key?: (list 1 2)))))
(print (try (method () (make <generic-function> required: 1 key?: (list 'a \"b\")))))
(print (try (method () (make <generic-function> required: 1 key?: (list a: 'b)))))
(print (try (method () (make <generic-function> required: 1 key?: '(a: . 5)))))
(print (list (fa (make <generic-function> required: 1 key?: (list a: b:)))
             (fa (make <generic-function> required: 1 key?: '()))))
(define g (make <generic-function> required: 1 key?: (list 1 2)))
(define-method g ((x <integer>) #key a) (list x a))
(print 'not-reached)"
  "\"ERR: invalid keywords (1 2)\"
\"ERR: invalid keywords (a b)\"
\"ERR: invalid keywords (a: b)\"
\"ERR: not a list: 5\"
((1 #f (a: b:)) (1 #f ()))
"
  :error "invalid keywords (1 2)")

 ;; Chapter 14: angle, as Common Lisp's phase -- a float, of the
 ;; argument's format
 (angle
  "(print (list (angle 1) (angle -1) (angle 1/2) (angle -1/2) (angle 0) (angle 2.0) (angle -2.0) (angle -1.0s0) (angle 1.0s0) (angle 0.0) (angle -0.0)))
   (print (list (magnitude -3) (magnitude -2.5s0)))"
  "(0.0 3.141592653589793 0.0 3.141592653589793 0.0 0.0 3.141592653589793 3.1415927s0 0.0s0 0.0 3.141592653589793)
(3 2.5s0)
")

 ;; Chapter 9: >, <= and the rest compare with binary< alone, with the
 ;; arguments reordered; a partial order's incomparable objects are
 ;; neither > nor <, and both <= and >=.
 (compare-by-binary-less
  "(define-class <ver> (<object>) (n init-keyword: n:))
   (define-method binary< ((a <ver>) (b <ver>)) (< (n a) (n b)))
   (define v1 (make <ver> n: 1))
   (define v2 (make <ver> n: 2))
   (print (list (<= v1 (make <ver> n: 1)) (<= v1 v2) (<= v2 v1) (> v2 v1) (> v1 v2) (> v1 (make <ver> n: 1))))
   (print (list (<= v1 v1 v2) (<= v1 v2 v1) (> v2 v1 v1) (> (make <ver> n: 3) v2 v1)))
   (define-class <set> (<object>) (bits init-keyword: bits:))
   (define-method binary< ((a <set>) (b <set>))
     (and (not (= (bits a) (bits b))) (= (logand (bits a) (bits b)) (bits a))))
   (define a (make <set> bits: 1))
   (define b (make <set> bits: 2))
   (print (list (> a b) (< a b) (<= a b) (>= a b)))
   (print (list (> 3 2 1) (> 3 3) (<= 1 1 2) (<= 2 1) (> #\\b #\\a) (<= #\\a #\\a)))"
  "(#t #t #f #t #f #f)
(#t #f #f #t)
(#f #f #t #t)
(#t #f #t #f #t #t)
")

 ;; Chapter 12: the default sequence functions work on a program's own
 ;; sequence classes through the iteration protocol, answering instances
 ;; of the class-for-copy: one the class names, or a <mutable-sequence>
 ;; of its own, made by make with size: and filled in order.
 (own-sequence-classes
  "(define-class <trio> (<sequence>) (a init-keyword: a:) (b init-keyword: b:) (c init-keyword: c:))
   (define-method initial-state ((t <trio>)) 0)
   (define-method next-state ((t <trio>) s) (if (< s 2) (+ s 1) #f))
   (define-method current-element ((t <trio>) s) (select s id? ((0) (a t)) ((1) (b t)) ((2) (c t))))
   (define-method class-for-copy ((t <trio>)) <vector>)
   (define tr (make <trio> a: 3 b: 1 c: 2))
   (print (list (reverse tr) (sort tr) (map (method (x) (* x 10)) tr) (concatenate tr '(4))))
   (print (list (copy-sequence tr) (add tr 0) (remove tr 1) (choose odd? tr) (union tr '(5))))
   (define-class <box> (<mutable-sequence>) (items init-keyword: items: init-value: (vector)))
   (define-method make ((c (singleton <box>)) #key (size 0) (fill #f))
     (next-method c items: (make <vector> size: size fill: fill)))
   (define-method initial-state ((b <box>)) (if (empty? (items b)) #f 0))
   (define-method next-state ((b <box>) s) (if (< (+ s 1) (size (items b))) (+ s 1) #f))
   (define-method current-element ((b <box>) s) (element (items b) s))
   (define-method (setter current-element) ((b <box>) s v) (set! (element (items b) s) v))
   (define-method element ((b <box>) k #key default) (element (items b) k))
   (define-method (setter element) ((b <box>) k v) (set! (element (items b) k) v))
   (define-method size ((b <box>)) (size (items b)))
   (define bx (as <box> '(3 1 2)))
   (define show (method (x) (if (instance? x <box>) (items x) (list 'not-a-box x))))
   (print (map show (list (reverse bx) (sort bx) (map (method (x) (* x 10)) bx) (concatenate bx '(4)))))
   (print (map show (list (copy-sequence bx) (add bx 0) (remove bx 1) (choose odd? bx))))"
  "(#(2 1 3) #(1 2 3) #(30 10 20) #(3 1 2 4))
(#(3 1 2) #(0 3 1 2) #(3 2) #(3 1) #(3 1 2 5))
(#(2 1 3) #(1 2 3) #(30 10 20) #(3 1 2 4))
(#(3 1 2) #(0 3 1 2) #(3 2) #(3 1))
")

 ;; A <unicode-string> holds characters above code 255 however it is
 ;; made -- make, as, concatenate, map -- and the sequence functions
 ;; answer <unicode-string>s of them.
 (wide-unicode-strings
  "(define try (method (f) (handler-case (f) ((<error>) 'error))))
   (define lam (as <character> 955))
   (print (make <unicode-string> size: 2 fill: lam))
   (print (list (concatenate \"λ\" \"λ\") (object-class (concatenate \"λ\" \"λ\"))))
   (print (try (method () (concatenate \"ab\" \"λ\"))))
   (print (as <unicode-string> (list lam #\\a)))
   (print (map identity (as <unicode-string> (list lam))))
   (print (concatenate (as <unicode-string> \"ab\") (list lam)))
   (print (try (method () (as <byte-string> (list lam)))))
   (print (map-as <unicode-string> (method (c) lam) \"ab\"))
   (print (bind ((s (make <unicode-string> size: 1))) (set! (element s 0) lam) s))
   (print (try (method () (bind ((s (make <byte-string> size: 1))) (set! (element s 0) lam) s))))
   (define u (as <unicode-string> (list #\\b lam #\\a)))
   (print (map (method (x) (list x (object-class x)))
               (list (reverse u) (add u #\\z) (copy-sequence u start: 1) (as-uppercase u)
                     (choose (method (c) #t) u) (remove u #\\a) (sort u)
                     (as <unicode-string> \"ba\"))))"
  "\"λλ\"
(\"λλ\" {the class <unicode-string>})
error
\"λa\"
\"λ\"
\"abλ\"
error
\"λλ\"
\"λ\"
error
((\"aλb\" {the class <unicode-string>}) (\"zbλa\" {the class <unicode-string>}) (\"λa\" {the class <unicode-string>}) (\"BΛA\" {the class <unicode-string>}) (\"bλa\" {the class <unicode-string>}) (\"bλ\" {the class <unicode-string>}) (\"abλ\" {the class <unicode-string>}) (\"ba\" {the class <unicode-string>}))
")

 ;; expt and atan2 of a single-float and an exact number answer a
 ;; single-float, by Common Lisp's contagion; of exact numbers alone, a
 ;; double-float, or for expt with an integer power, an exact number.
 (expt-atan2-formats
  "(define show (method (x) (list x (object-class x))))
   (print (map show (list (expt 2.0s0 2) (expt 2 2.0s0) (expt 2.0s0 1/2) (expt 4 0.5d0) (expt 2 1/2) (expt 1/2 2))))
   (print (map show (list (atan2 1.0s0 1) (atan2 1 1.0s0) (atan2 1 1) (atan2 1 1.0d0))))"
  "((4.0s0 {the class <single-float>}) (4.0s0 {the class <single-float>}) (1.4142135s0 {the class <single-float>}) (2.0 {the class <double-float>}) (1.4142135623730951 {the class <double-float>}) (1/4 {the class <ratio>}))
((0.7853982s0 {the class <single-float>}) (0.7853982s0 {the class <single-float>}) (0.7853981633974483 {the class <double-float>}) (0.7853981633974483 {the class <double-float>}))
")

 ;; find-pair refuses an element not a list after its match as well as
 ;; before (chapter 12), and checks a circular list's once (Bugs07 B21)
 (find-pair-checks-every-element
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (find-pair 'a '((a . 1) 5)))))
(print (try (method () (find-pair 'z '((a . 1) 5)))))
(print (try (method () (find-pair 'a '((a . 1) () (b . 2))))))
(print (try (method () (find-pair 'a '((a . 1) (b . 2) . 7)))))
(define c (list '(x . 0) '(a . 1) '(b . 2)))
(set! (cdr (cdr (cdr c))) c)
(print (try (method () (find-pair 'a c))))
(print (try (method () (find-pair 'x c))))
(print (try (method () (find-pair 'b c))))
(define d (list '(x . 0) '(a . 1) 9 '(b . 2)))
(set! (cdr (cdr (cdr (cdr d)))) (cdr d))
(print (try (method () (find-pair 'b d))))
(print (try (method () (find-pair 'x d))))"
  "\"ERR: find-pair: 5 is not a list\"
\"ERR: find-pair: 5 is not a list\"
(a . 1)
\"ERR: 7 is not an instance of {the class <list>}\"
(a . 1)
(x . 0)
(b . 2)
\"ERR: find-pair: 9 is not a list\"
\"ERR: find-pair: 9 is not a list\"
")

 ;; Lists and arrays.  An improper list has no size: design note 16 makes
 ;; it a <type-error>, of the tail; a circular one's is #f.  find-pair
 ;; passes over an element that is not a pair.  <pair> is not
 ;; instantiable (chapter 12).  An array of no dimensions has one element.
 (lists-and-arrays
  "(define try (method (f) (handler-case (f) ((<type-error> condition: c) (list 'type-error (type-error-value c))) ((<error>) 'error))))
   (print (map (method (l) (try (method () (size l)))) (list '(1 . 2) '(1 2 . 3) '(1 2 3 . 4) '() '(1) '(1 2 3))))
   (define c (list 1 2 3))
   (set! (cdr (cddr c)) c)
   (print (size c))
   (print (list (find-pair 'b '(() (b . 2))) (find-pair 'c '((a . 1) () (b . 2)))
                (try (method () (find-pair 'c '((a . 1) 5 (b . 2)))))))
   (print (list (try (method () (make <pair>))) (try (method () (make <pair> size: 2))) (make <list> size: 2)))
   (define a (make <array> dimensions: '() fill: 7))
   (print a)
   (print (list (dimensions a) (size a) (aref a)))
   (set! (aref a) 8)
   (print (list (aref a) (as <list> a) (key-sequence a) (map (method (x) (* x 2)) a)))
   (for-each ((x a)) () (set! (aref a) (+ x 1)))
   (print (list (aref a) (empty? a) (try (method () (aref a 0))) (try (method () (element a 0)))))"
  "((type-error 2) (type-error 3) (type-error 4) 0 1 3)
#f
((b . 2) #f error)
(error error (#f #f))
{<array> 7}
(() 1 7)
(8 (8) (#()) {<array> 16})
(9 #f error error)
")

 ;; Printing: a subnormal float with the fewest digits that read back as
 ;; it; a setter's generic function by the name as first spelled
 ;; (chapter 15), however it was made.
 (subnormal-floats-and-setter-names
  "(print (list 4.9e-324 1.0e-310 -4.9e-324 2.2250738585072014e-308
               (as <single-float> 1.0e-40) (as <single-float> 1.4e-45)))
   (define-method ZZ (x) x)
   (define-method (setter ZZ) (v x) v)
   (define-class <Pt> (<object>) (Xc init-value: 1))
   (define-generic-function (setter Yy) (v x))
   (print (list ZZ (setter ZZ) (setter Xc) (setter element) (setter Yy)))"
  "(5.0e-324 1.0e-310 -5.0e-324 2.2250738585072014e-308 1.0s-40 1.0s-45)
({the generic function ZZ} {the generic function (setter ZZ)} {the generic function (setter Xc)} {the generic function (setter element)} {the generic function (setter Yy)})
")

 ;; Chapter 11: as answers an instance of the class, or signals an error;
 ;; a string's elements must be characters; a table gets the keys.
 (as-to-predefined-classes
  "(define-method try (class c)
     (handler-case (as class c)
       ((<error> condition: e)
        (apply format #f (condition-format-string e) (condition-format-arguments e)))))
   (print (try <empty-list> (vector 1 2)))
   (print (try <empty-list> (vector)))
   (print (try <pair> (vector)))
   (print (try <pair> (vector 1)))
   (print (try <string> (vector #\\a 2)))
   (print (try <unicode-string> (vector 1)))
   (print (try <string> (list #\\a #\\b)))
   (print (try <table> (vector 1 2)))
   (print (try <table> (range from: 3 up-to: 5)))
   (print (try <integer> \"abc\"))
   (print (handler-case (concatenate \"ab\" (vector 65)) ((<error>) 'error)))"
  "\"as: #(1 2) cannot be converted to {the class <empty-list>}\"
()
\"as: #() cannot be converted to {the class <pair>}\"
(1)
\"a <byte-string> holds only 8-bit characters: 2\"
\"a string holds only characters: 1\"
\"ab\"
{table 0 => 1 1 => 2}
{table 0 => 3 1 => 4}
\"as: \\\"abc\\\" cannot be converted to {the class <integer>}\"
error
")

 ;; Chapter 9: id? takes object1 object2 #rest objects, as = and < do.
 (id-needs-two-arguments
  "(define-method try (f)
     (handler-case (f 1) ((<error>) 'error)))
   (print (map try (list id? = < > <= >=)))
   (print (handler-case (id? 1) ((<error>) 'error)))
   (print (list (id? 1 1) (id? 1 1 1) (id? 1 1 2)))"
  "(error error error error error error)
error
(#t #t #f)
")

 ;; A real argument never gives a complex result: no compiled program has
 ;; complex numbers, so both signal the same error.
 (real-arguments-real-results
  "(define-method show (thunk)
     (print (handler-case (thunk)
              ((<error> condition: c)
               (apply format #f (condition-format-string c) (condition-format-arguments c))))))
   (show (method () (sqrt -4)))
   (show (method () (sqrt -0.0)))
   (show (method () (log 0)))
   (show (method () (asin 2)))
   (show (method () (acos -1.5s0)))
   (show (method () (acosh 0.5)))
   (show (method () (atanh 1)))
   (show (method () (expt -8 1/3)))
   (show (method () (expt -8 2.0)))
   (show (method () (sqrt (as <extended-float> -4))))"
  "\"sqrt: the result would be complex: -4\"
-0.0
\"log: the argument must be positive: 0\"
\"asin: the result would be complex: 2\"
\"acos: the result would be complex: -1.5s0\"
\"acosh: the result would be complex: 0.5\"
\"atanh: the argument is out of range: 1\"
\"expt: the result would be complex: -8\"
64.0
\"sqrt: the result would be complex: -4.0l0\"
")

 ;; A <byte-string> holds only 8-bit characters: a string made with a wider
 ;; one is a <unicode-string>, or, where the class must be <byte-string>,
 ;; an error.
 (wide-characters-not-in-byte-strings
  "(define wide (as <character> 300))
   (define u (as <unicode-string> (list #\\a wide)))
   (define-method show (thunk)
     (bind ((x (handler-case (thunk)
                 ((<error> condition: c)
                  (apply format #f (condition-format-string c)
                         (condition-format-arguments c))))))
       (print (list (size x) (object-class x)))))
   (show (method () (format #f \"~a\" wide)))
   (show (method () (format #f \"x~ay\" (as <character> 255))))
   (show (method ()
           (bind ((s (make <string-stream>)))
             (format s \"~a~a\" wide u)
             (stream-contents s))))
   (show (method () (as <string> (as <symbol> u))))
   (show (method () (as <string> (as <keyword> u))))
   (show (method () (as <byte-string> 'abc)))
   (show (method () (as <byte-string> (as <symbol> u))))
   (show (method () (as-uppercase (as <unicode-string> (list (as <character> 255))))))
   (show (method () (as-uppercase (as <byte-string> (list (as <character> 255))))))
   (show (method () (as-uppercase! (as <byte-string> (list (as <character> 255))))))"
  "(1 {the class <unicode-string>})
(3 {the class <byte-string>})
(3 {the class <unicode-string>})
(2 {the class <unicode-string>})
(2 {the class <unicode-string>})
(3 {the class <byte-string>})
(48 {the class <unicode-string>})
(1 {the class <unicode-string>})
(48 {the class <unicode-string>})
(48 {the class <unicode-string>})
")

 ;; An argument-count error's message holds the count, and its condition
 ;; has no format arguments.
 (argument-count-condition
  "(define-method show (thunk)
     (print (handler-case (thunk)
              ((<error> condition: c)
               (list (condition-format-string c) (condition-format-arguments c))))))
   (define-method one (x) x)
   (define-generic-function gf (a b))
   (define-method gf ((a <integer>) b) a)
   (show (method () (car 1 2)))
   (show (method () (one)))
   (show (method () (gf 1)))
   (show (method () (gf 1 2 3)))"
  "(\"wrong number of arguments (2)\" ())
(\"wrong number of arguments (0)\" ())
(\"wrong number of arguments (1)\" ())
(\"wrong number of arguments (3)\" ())
")

 ;; Of equal arguments, min and max answer the first.
 (min-max-equal-arguments
  "(print (list (min 1 1.0) (min 1.0 1) (max 1 1.0) (max 1.0 1) (min 2 1.0 1) (max 1 2.0 2)))"
  "(1 1.0 1 1.0 1.0 2.0)
")

 (add-places
  "(bind ((v (make <stretchy-vector>)) (d (make <deque>)))
     (add! v 1) (add! v 2)
     (push-last d 1) (push-last d 2)
     (print (list (as <list> (add v 3)) (as <list> v) (as <list> (add! v 3))))
     (print (list (as <list> (add d 3)) (as <list> d)))
     (print (list (add #(1 2) 3) (add \"ab\" #\\c) (add '(1 2) 3))))"
  "((1 2 3) (1 2) (1 2 3))
((3 1 2) (1 2))
(#(3 1 2) \"cab\" (3 1 2))
")

 (add-and-concatenate-on-ranges
  "(define-method msg (thunk)
     (handler-case (thunk)
       ((<error> condition: c)
        (apply format #f (condition-format-string c) (condition-format-arguments c)))))
   (define-method show (r) (list (object-class r) r))
   (print (show (add (range from: 1 through: 3) 0)))
   (print (show (add (range from: 1 size: 2) 9)))
   (print (show (add! (range from: 1 size: 2) 'a)))
   (print (show (concatenate (range from: 1 size: 2) (range from: 3 size: 2))))
   (print (show (concatenate (range from: 1 size: 2) #(7) \"ab\")))
   (print (msg (method () (add (range from: 1) 0))))
   (print (msg (method () (concatenate (range from: 1) '(1)))))"
  "({the class <pair>} (0 1 2 3))
({the class <pair>} (9 1 2))
({the class <pair>} (a 1 2))
({the class <pair>} (1 2 3 4))
({the class <pair>} (1 2 7 #\\a #\\b))
\"add: the range is unbounded\"
\"concatenate: the range is unbounded\"
")

 (reverse!-and-sort!-in-place
  "(define-method sv (l) (bind ((v (make <stretchy-vector>))) (for-each ((e l)) () (add! v e)) v))
   (define-method dq (l) (bind ((v (make <deque>))) (for-each ((e l)) () (push-last v e)) v))
   (define-method try (name make)
     (bind ((a (make)) (r (reverse! a)) (b (make)) (s (sort! b)) (c (make)) (u (sort! c test: >)))
       (print (list name (as <list> a) (id? a r) (as <list> r)
                    (as <list> b) (id? b s) (as <list> s) (as <list> u)))))
   (try 'sov (method () (vector 3 1 2)))
   (try 'str (method () (as <byte-string> (list #\\c #\\a #\\b))))
   (try 'sv (method () (sv '(3 1 2))))
   (try 'dq (method () (dq '(3 1 2))))
   (try 'list (method () (list 3 1 2)))
   (bind ((v (sv '(5 4 3 2 1)))) (set! (size v) 3) (reverse! v) (add! v 9) (print (as <list> v)))
   (bind ((r (range from: 1 size: 3))) (print (list (id? r (reverse! r)) (as <list> r))))
   (bind ((r (range from: 3 by: -1 size: 3)) (s (sort! r)))
     (print (list (object-class s) s (as <list> r))))"
  "(sov (2 1 3) #t (2 1 3) (1 2 3) #t (1 2 3) (3 2 1))
(str (#\\b #\\a #\\c) #t (#\\b #\\a #\\c) (#\\a #\\b #\\c) #t (#\\a #\\b #\\c) (#\\c #\\b #\\a))
(sv (2 1 3) #t (2 1 3) (1 2 3) #t (1 2 3) (3 2 1))
(dq (2 1 3) #t (2 1 3) (1 2 3) #t (1 2 3) (3 2 1))
(list (3) #f (2 1 3) (1 2 3) #t (1 2 3) (3 2 1))
(3 4 5 9)
(#t (3 2 1))
({the class <pair>} (1 2 3) (3 2 1))
")

 (arrays-the-same-in-both
  "(define-method msg (thunk)
     (handler-case (thunk)
       ((<type-error> condition: c) (object-class c))
       ((<error> condition: c)
        (apply format #f (condition-format-string c) (condition-format-arguments c)))))
   (define a (make <array> dimensions: '(2 3) fill: 0))
   (print (list a (object-class a) (class-for-copy a) (instance? a <array>) (instance? a <vector>)))
   (bind ((v (make <array> dimensions: '(3) fill: 1)))
     (set! (element v 0) 3)
     (print (list v (object-class v) (dimensions v) (aref v 0))))
   (print (make <array> dimensions: '(0)))
   (print (map + a a))
   (print (as <array> '(1 2)))
   (print (msg (method () (make <array>))))
   (print (msg (method () (make <array> dimensions: 5))))
   (print (msg (method () (make <array> dimensions: '(2 -1)))))
   (print (msg (method () (element a '(1 5)))))
   (print (msg (method () (set! (element a '(1 9)) 3))))
   (print (msg (method () (aref a 1))))
   (print (msg (method () (aref a 9 1))))
   (print (msg (method () (set! (aref a 1 'x) 0))))
   (print (msg (method () (aref #(1 2) 1 1))))
   (print (msg (method () (dimensions 5))))
   (print (msg (method () (aref 5 1))))"
  "({<array> 0 0 0 0 0 0} {the class <%general-array>} {the class <%general-array>} #t #f)
(#(3 1 1) {the class <simple-object-vector>} (3) 3)
#()
{<array> 0 0 0 0 0 0}
#(1 2)
\"make: <array> requires dimensions:\"
\"make: the dimensions of an <array> are not non-negative integers: 5\"
\"make: the dimensions of an <array> are not non-negative integers: (2 -1)\"
\"element: there is no element at (1 5)\"
\"element: there is no element at (1 9)\"
\"aref: the wrong number of indices for {<array> 0 0 0 0 0 0}\"
\"aref: the index 9 is out of bounds\"
\"aref: the index x is out of bounds\"
\"aref: the wrong number of indices for #(1 2)\"
{the class <type-error>}
{the class <type-error>}
")

 (element-keys-the-same-in-both
  "(define-method msg (thunk)
     (handler-case (thunk)
       ((<type-error> condition: c) (object-class c))
       ((<error> condition: c)
        (apply format #f (condition-format-string c) (condition-format-arguments c)))))
   (define-method sv (l) (bind ((v (make <stretchy-vector>))) (for-each ((e l)) () (add! v e)) v))
   (define-method dq (l) (bind ((v (make <deque>))) (for-each ((e l)) () (push-last v e)) v))
   (define t (make <table>))
   (set! (element t 'a) 1)
   (for-each ((c (list '(1 2 3) #(1 2 3) \"abc\" (sv '(1 2 3)) (dq '(1 2 3))
                       (range from: 1 size: 3) t (make <array> dimensions: '(2 3)))))
             ()
     (print (list (msg (method () (element c 5)))
                  (msg (method () (element c 1.0)))
                  (msg (method () (element c 'x)))
                  (element c 1.5 default: 'd))))
   (print (list (element (range from: 10) 2.0) (msg (method () (element (range from: 10) -1)))))
   (bind ((l (list 1 2 3)) (v (vector 1 2 3)) (s (as <byte-string> \"abc\")) (d (dq '(1 2 3))))
     (set! (element l 1.0) 9) (set! (element v 2.0) 9) (set! (element s 0.0) #\\z)
     (set! (element d 0.0) 7)
     (print (list l v s (as <list> d)))
     (print (msg (method () (set! (element v 3) 0))))
     (print (msg (method () (set! (element l 'x) 0))))
     (print (msg (method () (set! (element s 0) 5)))))
   (print (msg (method () (set! (element (make <unicode-string> size: 1) 0) 5))))"
  "(\"element: there is no element at the index 5\" 2 \"element: there is no element at the index x\" d)
(\"element: there is no element at the index 5\" 2 \"element: there is no element at the index x\" d)
(\"element: there is no element at the index 5\" #\\b \"element: there is no element at the index x\" d)
(\"element: there is no element at the index 5\" 2 \"element: there is no element at the index x\" d)
(\"element: there is no element at the index 5\" 2 \"element: there is no element at the index x\" d)
(\"element: there is no element at the index 5\" 2 \"element: there is no element at the index x\" d)
(\"element: the table has no key 5\" \"element: the table has no key 1.0\" \"element: the table has no key x\" d)
(\"element: there is no element for the key 5\" \"element: there is no element for the key 1.0\" \"element: there is no element for the key x\" d)
(12 \"element: there is no element at the index -1\")
((1 9 3) #(1 2 9) \"zbc\" (7 2 3))
\"element: there is no element at the index 3\"
\"element: there is no element at the index x\"
\"a <byte-string> holds only 8-bit characters: 5\"
\"a string holds only characters: 5\"
")

 (first-second-third-last-default
  "(define-method msg (thunk)
     (handler-case (thunk)
       ((<error> condition: c)
        (apply format #f (condition-format-string c) (condition-format-arguments c)))))
   (print (list (first '() default: 1) (second #(1) default: 2) (third \"ab\" default: 3)
                (last #() default: 4) (first '(9) default: 1) (last (range from: 1 size: 3))))
   (print (list (msg (method () (first '()))) (msg (method () (third #(1 2))))
                (msg (method () (last '()))) (msg (method () (last (range from: 1))))
                (msg (method () (first '() foo: 1)))))
   (bind ((v (vector 1 2 3)))
     (set! (first v) 'a) (set! (third v) 'c) (set! (last v) 'z)
     (print v))
   (print (list (msg (method () (set! (second (vector 1)) 0)))
                (msg (method () (set! (last (vector)) 0)))))"
  "(1 2 3 4 9 3)
(\"element: there is no element at the index 0\" \"element: there is no element at the index 2\" \"last: the sequence is empty\" \"last: the sequence is unbounded\" \"keyword argument not accepted: foo:\")
#(a 2 z)
(\"element: there is no element at the index 1\" \"last: the sequence is empty\")
")

 (range-by-zero-with-a-bound
  "(define-method show (r)
     (list (size r) (if (size r) (as <list> r) (list (first r) (element r 100)))))
   (print (show (range from: 1 up-to: 5 by: 0)))
   (print (show (range from: 5 up-to: 5 by: 0)))
   (print (show (range from: 1 through: 1 by: 0)))
   (print (show (range from: 2 through: 1 by: 0)))
   (print (show (range from: 1 up-to: 5 by: 0 size: 3)))
   (print (show (make <range> from: 1 through: 5 by: 0)))"
  "(#f (1 1))
(0 ())
(#f (1 1))
(0 ())
(3 (1 1 1))
(#f (1 1))
")

 (copy-sequence-and-fill!-bounds
  "(define-method msg (thunk)
     (handler-case (thunk)
       ((<error> condition: c)
        (apply format #f (condition-format-string c) (condition-format-arguments c)))))
   (for-each ((c (list '(1 2 3) (vector 1 2 3) \"abc\" (range from: 1 size: 3))))
             ()
     (print (list (msg (method () (copy-sequence c start: 1 end: 9)))
                  (msg (method () (copy-sequence c start: 5)))
                  (msg (method () (copy-sequence c start: 2 end: 1)))
                  (copy-sequence c start: 1 end: 3))))
   (for-each ((c (list (list 1 2 3) (vector 1 2 3))))
             ()
     (print (list (msg (method () (fill! c 0 start: 1 end: 9)))
                  (msg (method () (fill! c 0 start: -1)))
                  (fill! c 0 start: 1 end: 2))))"
  "(\"copy-sequence: bad start: or end: for (1 2 3): 1 9\" \"copy-sequence: bad start: or end: for (1 2 3): 5 #f\" \"copy-sequence: bad start: or end: for (1 2 3): 2 1\" (2 3))
(\"copy-sequence: bad start: or end: for #(1 2 3): 1 9\" \"copy-sequence: bad start: or end: for #(1 2 3): 5 #f\" \"copy-sequence: bad start: or end: for #(1 2 3): 2 1\" #(2 3))
(\"copy-sequence: bad start: or end: for \\\"abc\\\": 1 9\" \"copy-sequence: bad start: or end: for \\\"abc\\\": 5 #f\" \"copy-sequence: bad start: or end: for \\\"abc\\\": 2 1\" \"bc\")
(\"copy-sequence: bad start: or end: for {range 1 by 1 size 3}: 1 9\" \"copy-sequence: bad start: or end: for {range 1 by 1 size 3}: 5 #f\" \"copy-sequence: bad start: or end: for {range 1 by 1 size 3}: 2 1\" {range 2 by 1 size 2})
(\"fill!: bad start: or end: for (1 2 3): 1 9\" \"fill!: bad start: or end: for (1 2 3): -1 #f\" (1 0 3))
(\"fill!: bad start: or end: for #(1 2 3): 1 9\" \"fill!: bad start: or end: for #(1 2 3): -1 #f\" #(1 0 3))
")

 (signal-and-error-first-argument
  "(define-method msg (thunk)
     (handler-case (thunk)
       ((<error> condition: c)
        (apply format #f (condition-format-string c) (condition-format-arguments c)))))
   (print (msg (method () (signal 42))))
   (print (msg (method () (error 'sym \"a\"))))
   (print (msg (method () (cerror \"go\" 42))))
   (print (msg (method () (signal (make <simple-error> format-string: \"e\") 3))))
   (print (msg (method () (error (make <simple-error> format-string: \"e\")))))
   (print (msg (method () (error \"x ~a\" 1))))"
  "\"signal: not a condition or a string: 42\"
\"error: not a condition or a string: sym\"
\"error: not a condition or a string: 42\"
\"signal: arguments after a condition: (3)\"
\"e\"
\"x 1\"
")

 (type-error-wording
  "(define-method msg (thunk)
     (handler-case (thunk)
       ((<error> condition: c)
        (list (condition-format-string c) (condition-format-arguments c)))))
   (print (msg (method () (car 5))))
   (print (msg (method () (cdr \"x\"))))
   (print (msg (method () (logand 1.5 2))))
   (print (msg (method () (apply 5 '()))))
   (print (msg (method () (condition-format-string (make <type-error> value: 1 type: <string>)))))
   (print (msg (method () (type-error-value (make <simple-warning> format-string: \"w\")))))"
  "(\"not a list: ~s\" (5))
(\"not a list: ~s\" (\"x\"))
(\"not an integer: ~s\" (1.5))
(\"not a function: ~s\" (5))
(\"no applicable method for condition-format-string\" ())
(\"no applicable method for type-error-value\" ())
")

 (size-setter-of-deques-and-stretchy-vectors
  "(define-method msg (thunk)
     (handler-case (thunk)
       ((<error> condition: c)
        (apply format #f (condition-format-string c) (condition-format-arguments c)))))
   (bind ((d (make <deque> size: 5 fill: 10)))
     (print (list (set! (size d) 7) (as <list> d) (set! (size d) 3) (as <list> d)))
     (push d 0) (set! (size d) 2) (push-last d 9)
     (print (as <list> d)))
   (bind ((v (make <stretchy-vector>)))
     (add! v 1) (add! v 2)
     (print (list (set! (size v) 4) v (msg (method () (set! (size v) -1))) v)))
   (print (msg (method () (set! (size (make <deque>)) 'x))))"
  "(7 (10 10 10 10 10 #f #f) 3 (10 10 10))
(0 10 9)
(4 {<stretchy-vector> 1 2 #f #f} \"(setter size): the size must be a non-negative integer: -1\" {<stretchy-vector> 1 2 #f #f})
\"(setter size): the size must be a non-negative integer: x\"
")

 (make-size-messages
  "(define-method msg (thunk)
     (handler-case (thunk)
       ((<error> condition: c)
        (apply format #f (condition-format-string c) (condition-format-arguments c)))))
   (for-each ((c (list <list> <vector> <simple-object-vector> <byte-string> <unicode-string>
                       <string> <stretchy-vector> <deque>)))
             ()
     (print (list (msg (method () (make c size: -1))) (msg (method () (make c size: 'x))))))
   (print (msg (method () (make <unicode-string> size: 1 fill: 5))))"
  "(\"make: size: must be a non-negative integer: -1\" \"make: size: must be a non-negative integer: x\")
(\"make: size: must be a non-negative integer: -1\" \"make: size: must be a non-negative integer: x\")
(\"make: size: must be a non-negative integer: -1\" \"make: size: must be a non-negative integer: x\")
(\"make: size: must be a non-negative integer: -1\" \"make: size: must be a non-negative integer: x\")
(\"make: size: must be a non-negative integer: -1\" \"make: size: must be a non-negative integer: x\")
(\"make: size: must be a non-negative integer: -1\" \"make: size: must be a non-negative integer: x\")
(\"make: size: must be a non-negative integer: -1\" \"make: size: must be a non-negative integer: x\")
(\"make: size: must be a non-negative integer: -1\" \"make: size: must be a non-negative integer: x\")
\"make: fill: must be a character: 5\"
")

 ;; Chapter 12, concatenate and sort!: an empty sequence after a list, and
 ;; an empty stretchy vector, are no different from any other.
 (concatenate-empty-onto-list
  "(print (concatenate '(1) '()))
   (print (concatenate '(1) (vector) \"\" (make <deque>) '(2)))
   (print (concatenate '() '() '()))
   (print (sort! (make <stretchy-vector>)))
   (print (sort! (as <stretchy-vector> '(3 1 2))))"
  "(1)
(1 2)
()
{<stretchy-vector>}
{<stretchy-vector> 1 2 3}
")

 ;; Chapter 12: copies keep the elements in order, for a stretchy vector
 ;; (whose add puts the new element at the end) as for any sequence; and a
 ;; deque's copy is made in time linear in its size.
 (sequence-copies-in-order
  "(define s (as <stretchy-vector> '(1 2 3)))
   (print (list (copy-sequence s) (copy-sequence s start: 1) (choose odd? s)))
   (print (list (remove s 2) (intersection s '(1 2)) (choose-by odd? '(1 2 3) s)))
   (print (shallow-copy s))
   (define d (make <deque> size: 3 fill: 1))
   (set! (element d 0) 'x)
   (print (list (copy-sequence d) (remove d 1) (add d 'y)))
   (print (size (copy-sequence (make <deque> size: 2000 fill: 1))))"
  "({<stretchy-vector> 1 2 3} {<stretchy-vector> 2 3} {<stretchy-vector> 1 3})
({<stretchy-vector> 1 3} {<stretchy-vector> 1 2} {<stretchy-vector> 1 3})
{<stretchy-vector> 1 2 3}
({<deque> x 1 1} {<deque> x} {<deque> y x 1 1})
2000
")
 ;; A collection too large for memory is the error out of memory, which a
 ;; handler can catch, and the program goes on, whatever the size asked
 ;; (Bugs08 C9)
 (out-of-memory
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define huge 1000000000000000)
(print (try (method () (size (make <vector> size: huge)))))
(print (try (method () (size (make <byte-string> size: huge)))))
(print (try (method () (size (make <unicode-string> size: huge)))))
(print (try (method () (size (make <array> dimensions: (list 100000 100000 100000))))))
(print (try (method () (size (make <stretchy-vector> size: huge)))))
(print (try (method () (size (make <deque> size: huge)))))
(define sv (make <stretchy-vector>))
(print (try (method () (set! (size sv) huge))))
(define dq (make <deque>))
(push dq 1)
(print (try (method () (set! (size dq) huge))))
(print (list (size dq) (first dq)))
(set! (size dq) 3)
(print (as <list> dq))
(print (size (make <vector> size: 1000000)))
(print (try (method () (size (make <vector> size: 1099511627776)))))
(print (try (method () (size (make <byte-string> size: 17592186044416)))))
(print (size (make <vector> size: 1000000)))"
  "\"ERR: out of memory\"
\"ERR: out of memory\"
\"ERR: out of memory\"
\"ERR: out of memory\"
\"ERR: out of memory\"
\"ERR: out of memory\"
\"ERR: out of memory\"
\"ERR: out of memory\"
(1 1)
(1 #f #f)
1000000
\"ERR: out of memory\"
\"ERR: out of memory\"
1000000
")
 ;; An array with a zero dimension has no elements, whatever the others
 ;; are (Bugs08 L14)
 (array-with-a-huge-and-a-zero-dimension
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define a (make <array> dimensions: (list 17592186044416 0)))
(print (list a (size a) (dimensions a) (empty? a)))
(print (try (method () (aref a 0 0))))
(print (try (method () (aref a 5 0))))
(print (as <list> a))
(define b (make <array> dimensions: (list 0 4611686018427387903)))
(print (list b (size b) (dimensions b)))
(print (try (method () (make <array> dimensions: (list 3 0 17592186044416)))))
(print (map (method (x) x) (make <array> dimensions: (list 2 0))))"
  "({<array>} 0 (17592186044416 0) #t)
\"ERR: aref: the index 0 is out of bounds\"
\"ERR: aref: the index 0 is out of bounds\"
()
({<array>} 0 (0 4611686018427387903))
{<array>}
{<array>}
")
 ;; Growing or shrinking a sequence past a megabyte an element at a time
 ;; does not collect the heap each time (Bugs07 L7).
 (size-setter-past-a-megabyte
  "(define sv (make <stretchy-vector>))
(for ((i 0 (+ i 1))) ((= i 200000)) (set! (size sv) (+ i 1)))
(for ((i 0 (+ i 1))) ((= i 1000)) (set! (size sv) (- (size sv) 1)))
(define d (make <deque>))
(for ((i 0 (+ i 1))) ((= i 200000)) (set! (size d) (+ i 1)))
(for ((i 0 (+ i 1))) ((= i 300)) (make <vector> size: 132000))
(print (list (size sv) (size d)))"
  "(199000 200000)
")
 ;; Walking onto the tail of a dotted list is a <type-error> of the tail
 ;; (design note 16); finishing before it answers normally.
 (improper-lists
  "(define-method try (f) (handler-case (f) ((<type-error> condition: c) (format #f \"TYPE-ERR: ~a\" c)) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (append '(1 . 2) '(3)))))
(print (try (method () (element '(1 2 . 3) 1))))
(print (try (method () (element '(1 2 . 3) 2))))
(print (try (method () (element '(1 2 . 3) 2 default: 0))))
(print (try (method () (apply list 1 '(2 . 3)))))
(print (try (method () `(1 ,@'(2 . 3) 4))))
(print (try (method () (size '(1 2 . 3)))))
(print (try (method () (concatenate '(1 . 2) '(3)))))
(print (try (method () (reverse '(1 2 . 3)))))
(print (try (method () (map identity '(1 2 . 3)))))
(print (try (method () (member? 3 '(1 2 . 3)))))
(print (try (method () (as <vector> '(1 2 . 3)))))
(print (try (method () (last '(1 2 . 3)))))
(print (try (method () (copy-sequence '(1 2 . 3)))))
(print (try (method () (do (method (x) x) '(1 2 . 3)))))
(print (try (method () (for-each ((x '(1 2 . 3))) () x))))
(print (try (method () (remove! '(1 2 . 3) 2))))
(print (try (method () (find-pair 5 '((1 . 2) . 3)))))
(print (try (method () (bind ((l (list 1 2))) (set! (cdr (cdr l)) 3) (set! (element l 2) 9) l))))
(print (try (method () (bind ((l (list 1 2))) (set! (cdr (cdr l)) 3) (reverse! l)))))
(print (try (method () (concatenate '(1) '(2 . 3)))))
(print (try (method () (append '(1) '(2 . 3)))))
(print (try (method () (member? 1 '(1 . 2)))))
(print (try (method () (element '(1 2 . 3) -1 default: 0))))
(print (try (method () (element '(1 2 . 3) 5 default: 0))))
(print (try (method () (= '(1 2 . 3) '(1 2 . 3)))))
(print (try (method () (bind ((p <pair> '(1 2 . 3)) (n 0)) (for-each ((x p)) () (set! n (+ n x))) n))))
(print (try (method () (bind ((s 0)) (do (method (x) (set! s (+ s x))) '(1 2)) s))))
(print (try (method () (apply list 1 '(2 3)))))
(print (try (method () `(1 ,@'(2 3) . 4))))
(print (try (method () (append '(1) 5 '(2)))))
(print (try (method () (reverse '(1 2 3)))))
(print (try (method () (any? even? '(1 2 . 3)))))
(print (try (method () (any? odd? '(1 2 . 3)))))"
  "\"TYPE-ERR: 2 is not an instance of {the class <list>}\"
2
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
\"TYPE-ERR: 2 is not an instance of {the class <list>}\"
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
(1 2 . 3)
(1 . 2)
0
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
#t
\"TYPE-ERR: 3 is not an instance of {the class <list>}\"
3
(1 2 3)
(1 2 3 . 4)
\"TYPE-ERR: 5 is not an instance of {the class <list>}\"
(3 2 1)
#t
#t
")
 ;; count: is the countth occurrence, counting from 1: below 1 there is none,
 ;; and an empty pattern occurs at each index up to the size and no further.
 (subsequence-position-count
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (subsequence-position \"ab\" \"\" count: 4))
(print (subsequence-position \"ab\" \"\" count: 3))
(print (subsequence-position \"ab\" \"\" count: 1))
(print (subsequence-position '(1 2 3) '(2) count: 0))
(print (subsequence-position \"ab\" \"\" count: 0))
(print (subsequence-position '(1 2 3) '(2) count: -2))
(print (subsequence-position \"abab\" \"ab\" count: 2))
(print (subsequence-position \"abab\" \"ab\" count: 3))
(print (subsequence-position \"aaa\" \"aa\" count: 2))
(print (subsequence-position \"abab\" \"ab\"))
(print (try (method () (subsequence-position \"abab\" \"ab\" count: 1.5))))"
  "#f
2
0
#f
#f
#f
2
#f
1
0
\"ERR: subsequence-position: count: must be an integer: 1.5\"
")
 ;; Element i of a range is from + i*by, the first one too (with a float
 ;; step, a float), and reverse has the same elements, last first.
 (range-elements
  "(define r (range from: 1 by: 0.5 up-to: 3))
(print (first r))
(print (member? (first r) r))
(print (as <list> r))
(define q (range from: 0 by: 0.1 size: 4))
(print (list (last q) (element q 3) (first q)))
(print (as <list> (reverse q)))
(print (first (range from: 1 by: 0.0 size: 2)))
(print (as <list> (range from: 1 by: 0.0 size: 2)))
(print (first (range from: 1/2 by: 1)))
(print (for-each ((x (range from: 1 by: 0.5 size: 1))) () (print x)))
(print (map identity (range from: 1 by: 0.5 size: 2)))
(define z (range from: 1 by: 0.0 size: 3))
(print (list (last z) (element z 2) (size z) (member? 1 z) (member? 1.0 z)))
(print (as <list> (reverse z)))
(print (as <list> (range from: 2 by: 0 size: 2)))
(print (size (range from: 2 by: 0.0 up-to: 1)))
(print (as <list> (copy-sequence z)))
(print (= z (range from: 1 by: 0.0 size: 3)))
(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (reverse (range from: 1)))))
(print (as <list> (reverse (range from: 1 by: 0.1 size: 5))))
(print (as <list> (reverse (range from: 5 by: -2 through: -1))))
(print (size (reverse (range from: 1 size: 0))))
(print (as <list> (reverse! (range from: 1 by: 0.5 up-to: 3))))"
  "1.0
#t
(1.0 1.5 2.0 2.5)
(0.30000000000000004 0.30000000000000004 0.0)
(0.30000000000000004 0.2 0.1 0.0)
1.0
(1.0 1.0)
1/2
1.0
#f
(1.0 1.5)
(1.0 1.0 3 #t #f)
(1.0 1.0 1.0)
(2 2)
0
(1.0 1.0 1.0)
#t
\"ERR: reverse: the range is unbounded\"
(1.4 1.3 1.2 1.1 1.0)
(-1 1 3 5)
0
(2.5 2.0 1.5 1.0)
")
 ;; range's bounds and step must be real numbers and its size a
 ;; non-negative integer, as make's size: must.
 (range-arguments
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (size (range size: 1.5)))))
(print (try (method () (size (range size: 5/2)))))
(print (try (method () (size (range size: -1.5)))))
(print (try (method () (size (range size: -1)))))
(print (try (method () (range from: 'a size: 1))))
(print (try (method () (range by: 'b))))
(print (try (method () (range up-to: \"x\"))))
(print (try (method () (range through: #\\a))))
(print (try (method () (range from: #f))))
(print (try (method () (size (range up-to: #f size: #f from: 2)))))
(print (try (method () (size (range up-to: 5 size: 3)))))
(print (try (method () (size (range size: 0)))))
(print (try (method () (as <list> (range from: 1.5 by: 1/2 through: 3)))))"
  "\"ERR: range: size: must be a non-negative integer: 1.5\"
\"ERR: range: size: must be a non-negative integer: 5/2\"
\"ERR: range: size: must be a non-negative integer: -1.5\"
\"ERR: range: size: must be a non-negative integer: -1\"
\"ERR: range: from: must be a real number: a\"
\"ERR: range: by: must be a real number: b\"
\"ERR: range: up-to: must be a real number: \\\"x\\\"\"
\"ERR: range: through: must be a real number: #\\\\a\"
\"ERR: range: from: must be a real number: #f\"
#f
3
0
(1.5 2.0 2.5 3.0)
")
 ;; A count: below 1 removes or replaces none, and a skip: below 1 skips
 ;; none; no count: (or #f) is every match.
 (count-below-one
  "(print (remove '(1 2 1 3) 1 count: -1))
(print (remove '(1 2 1 3) 1 count: 0))
(print (remove '(1 2 1 3) 1 count: 1))
(print (remove '(1 2 1 3) 1 count: #f))
(print (remove '(1 2 1 3) 1))
(print (remove! (list 1 2 1 3) 1 count: -1))
(print (remove! (list 1 2 1 3) 1 count: #f))
(print (remove! (list 1 2 1 3) 1 count: 1))
(print (remove! (make <deque> size: 3 fill: 1) 1 count: -1))
(print (remove! (make <deque> size: 3 fill: 1) 1 count: #f))
(print (remove! (make <stretchy-vector> size: 3 fill: 1) 1 count: -1))
(print (remove #(1 2 1) 1 count: -5))
(print (replace-elements! (list 1 2 1 3) odd? (method (x) 0) count: -1))
(print (replace-elements! (list 1 2 1 3) odd? (method (x) 0) count: 0))
(print (replace-elements! (list 1 2 1 3) odd? (method (x) 0) count: 2))
(print (replace-elements! (list 1 2 1 3) odd? (method (x) 0) count: #f))
(print (replace-elements! (list 1 2 1 3) odd? (method (x) 0)))
(print (find-key '(1 2 3 4) even? skip: -1))
(print (find-key '(1 2 3 4) even? skip: 0))
(print (find-key '(1 2 3 4) even? skip: 1))
(print (find-key '(1 2 3 4) even? skip: 2))
(print (as <list> (remove! (range from: 1 up-to: 5) 2 count: -1)))
(print (as <list> (remove! (range from: 1 up-to: 5) 2)))"
  "(1 2 1 3)
(1 2 1 3)
(2 1 3)
(2 3)
(2 3)
(1 2 1 3)
(2 3)
(2 1 3)
{<deque> 1 1 1}
{<deque>}
{<stretchy-vector> 1 1 1}
#(1 2 1)
(1 2 1 3)
(1 2 1 3)
(0 2 0 3)
(0 2 0 0)
(0 2 0 0)
1
1
3
#f
(1 2 3 4)
(1 3 4)
")
 ;; Backward iteration of arrays and bounded ranges; map-as only to a
 ;; mutable collection make can make, sequences in order and anything else by
 ;; key; as to a sequence class only if mutable; fill!'s start: and end: only
 ;; for a sequence.
 (collection-classes
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define a (make <array> dimensions: '(2 2) fill: 0))
(print (try (method () (key-sequence a))))
(print (try (method () (element a '(1 1)))))
(print (try (method () (element a 1))))
(print (try (method () (instance? a <sequence>))))
(print (try (method () (instance? a <mutable-sequence>))))
(print (try (method () (instance? a <explicit-key-collection>))))
(print (try (method () (fill! a 1 start: 2))))
(print (try (method () (as <list> a))))
(print (try (method () (final-state (range from: 1 up-to: 4)))))
(print (try (method () (bind ((r (range from: 1 up-to: 4)) (s (final-state r))) (current-element r (previous-state r s))))))
(print (try (method () (map-as <range> identity '(1 2)))))
(print (try (method () (map-as <sequence> identity '(1 2)))))
(print (try (method () (as <range> '(1 2)))))
(print (try (method () (as <sequence> '(1 2)))))
(print (try (method () (map identity a))))
(print (try (method () (size a))))
(print (try (method () (dimensions (map identity a)))))
(print (try (method () (subclass? <array> <sequence>))))
(print (try (method () (subclass? <vector> <mutable-explicit-key-collection>))))
(print (try (method () (bind ((r <list> '())) (for ((s (final-state a) (previous-state a s)) (n 0 (+ n 1))) ((not s) n))))))
(print (try (method () (final-state (range from: 1)))))
(print (try (method () (final-state (range from: 1 size: 0)))))
(print (try (method () (as <sequence> (make <table>)))))
(print (try (method () (map-as <mutable-sequence> identity '(1 2)))))
(print (try (method () (map-as <vector> identity '(1 2)))))
(print (try (method () (map-as <table> identity '(1 2)))))
(print (try (method () (fill! (list 1 2 3) 0 start: 1))))
(print (try (method () (bind ((t (make <table>))) (set! (element t 'a) 1) (fill! t 0 start: 5) (element t 'a)))))
(define b (make <array> dimensions: '(2 3)))
(for ((i 0 (+ i 1))) ((= i 6)) (set! (aref b (floor/ i 3) (modulo i 3)) i))
(print (for ((s (final-state b) (previous-state b s)) (l '() (cons (current-element b s) l))) ((not s) l)))
(print (bind ((r (range from: 10 by: -2 size: 3))) (for ((s (final-state r) (previous-state r s)) (l '() (cons (current-element r s) l))) ((not s) l))))
(print (try (method () (map-as <mutable-collection> identity '(1 2)))))
(print (try (method () (as <mutable-sequence> (make <table>)))))
(define-class <bag> (<sequence>) (items init-keyword: items: init-value: '()))
(define-method initial-state ((b <bag>)) (initial-state (items b)))
(define-method next-state ((b <bag>) s) (next-state (items b) s))
(define-method current-element ((b <bag>) s) (current-element (items b) s))
(define-method class-for-copy ((b <bag>)) <table>)
(print (map (method (x) (* x 10)) (make <bag> items: '(1 2 3))))
(print (map + '(1 2) #(10 20 30)))
(print (map + (make <table>) '(1)))
(print (map-as <deque> + '(1 2) #(10 20)))
(print (map-as <string> as-uppercase \"ab\"))
(print (map-as <list> identity (range from: 1 size: 3)))"
  "(#(0 0) #(0 1) #(1 0) #(1 1))
0
\"ERR: element: there is no element for the key 1\"
#f
#f
#t
{<array> 1 1 1 1}
(1 1 1 1)
2
2
\"ERR: map-as: the class is not a mutable collection: {the class <range>}\"
\"ERR: map-as: the class is not a mutable collection: {the class <sequence>}\"
{range 1 by 1 size 2}
(1 2)
{<array> 1 1 1 1}
4
(2 2)
#f
#t
4
\"ERR: final-state: the range is unbounded\"
#f
\"ERR: as: {table} cannot be converted to {the class <sequence>}\"
\"ERR: cannot make an instance of this class: {the class <mutable-sequence>}\"
#(1 2)
{table 0 => 1 1 => 2}
(1 0 0)
0
(0 1 2 3 4 5)
(10 8 6)
\"ERR: cannot make an instance of this class: {the class <mutable-collection>}\"
\"ERR: cannot make an instance of this class: {the class <mutable-sequence>}\"
{table 0 => 10 1 => 20 2 => 30}
(11 22)
{table}
{<deque> 11 22}
\"AB\"
(1 2 3)
")
 ;; A program's size and element methods for the library's classes change
 ;; only its own calls of them, and first, second and third (design note
 ;; 28); the library's functions use its own.  For a program's own class
 ;; they use the program's.
 (library-own-size-and-element
  "(define-method size ((v <simple-object-vector>)) 1)
(define-method element ((v <simple-object-vector>) (i <integer>) #key default) (list 'el i))
(define v (vector 'a 'b 'c))
(print (list (size v) (element v 1) (first v) (third v)))
(print (list (last v) (copy-sequence v) (find-key v (method (x) (id? x 'b)))
             (key-sequence v) (dimensions v) (sort (vector 3 1 2)) (fill! (vector 1 2 3) 0 start: 1)))
(print (format #f \"~a\" v))
(define-method element ((s <byte-string>) (i <integer>) #key default) #\\z)
(print (list (element \"abc\" 0) (first \"abc\") (last \"abc\") (format #f \"~a!\" \"abc\") (as <list> \"abc\")))
(define-class <three> (<sequence>))
(define-method initial-state ((s <three>)) 0)
(define-method next-state ((s <three>) i) (if (< i 2) (+ i 1) #f))
(define-method current-element ((s <three>) i) (* 10 i))
(define-method size ((s <three>)) 2)
(define t3 (make <three>))
(print (list (size t3) (last t3) (as <list> t3) (key-sequence t3)))"
  "(1 (el 1) (el 0) (el 2))
(c #(a b c) 1 {range 0 by 1 size 3} (3) #(1 2 3) #(1 0 0))
\"#(a b c)\"
(#\\z #\\z #\\c \"abc!\" (#\\a #\\b #\\c))
(2 20 (0 10 20) {range 0 by 1 size 2})
")
 ;; A program's add! on <stretchy-vector> replaces the library's; one that
 ;; passes the call on reaches add! on <sequence>, which adds to a copy.
 ;; The library's string streams, and its add, remove! and
 ;; remove-duplicates! on its own stretchy vectors, add as the library does
 ;; (Bugs07 C1).
 (library-own-stretchy-add
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-method add! ((v <stretchy-vector>) e) (next-method))
(print (add! (make <stretchy-vector>) 1))
(print (format #f \"~a\" 'abc))
(print (try (method () (error \"x ~a\" 1))))
(define s (as <stretchy-vector> '(1 2 3)))
(print (list (add s 4) s (remove! s 2) (remove-duplicates! (as <stretchy-vector> '(1 1 2)))))"
  "{<stretchy-vector> 1}
\"abc\"
\"ERR: x 1\"
({<stretchy-vector> 1 2 3 4} {<stretchy-vector> 1 3} {<stretchy-vector> 1 3} {<stretchy-vector> 1 2})
")
 ;; concatenate's checks of its arguments, and a string stream's contents,
 ;; walk the library's own list and stretchy vector as the library does,
 ;; not by a program's every? (Bugs07 C2).
 (library-own-every
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-method every? ((f <function>) (l <pair>) #rest more) #f)
(define-method every? ((f <function>) (l <stretchy-vector>) #rest more) #f)
(print (concatenate (vector 1) (vector 2)))
(print (concatenate \"ab\" \"cd\"))
(print (format #f \"~a\" \"xyz\"))
(print (try (method () (concatenate (range from: 0) '(1)))))
(print (every? even? '(1 2)))"
  "#(1 2)
\"abcd\"
\"xyz\"
\"ERR: concatenate: the range is unbounded\"
#f
")
 ;; The same for lists, whose classes have no slots (Bugs07 L1).
 (library-own-size-of-lists
  "(define-method size ((x <list>)) 1)
(define v (vector 1 2 3))
(define l (list 1 2 3))
(print (list (size l) (concatenate v l) (as <vector> l) (sort v) (sort l)))"
  "(1 #(1 2 3 1 2 3) #(1 2 3) #(1 2 3) (1 2 3))
")
 ;; The least integer, -2^62, and the float equal to it hash alike.
 (hash-of-least-integer
  "(print (list (= -4611686018427387904 -4.611686018427387904e18)
             (= (=hash -4611686018427387904) (=hash -4.611686018427387904e18))))"
  "(#t #t)
")
 ;; Floats and ratios that are not integers spread over a table's buckets:
 ;; the low bits of their hashes differ (Bugs06 C13).  Numbers that are =
 ;; still hash alike.
 (hash-of-fractions
  "(define-method spread (keyf)
  (bind ((seen (make <table>)))
    (for ((i 0 (+ i 1))) ((= i 1000)) (set! (element seen (modulo (=hash (keyf i)) 65536)) #t))
    (size seen)))
(print (> (spread (method (i) (+ i 0.5))) 900))
(print (> (spread (method (i) (+ i 1/7))) 900))
(define-method fill-table (n keyf)
  (bind ((tb (make <table>)))
    (for ((i 0 (+ i 1))) ((= i n)) (set! (element tb (keyf i)) i))
    tb))
(define tb (fill-table 40000 (method (i) (+ i 0.5))))
(define tr (fill-table 40000 (method (i) (+ i 1/7))))
(print (list (size tb) (element tb 3.5) (element tb 7/2) (size tr) (element tr 22/7)))
(print (list (= (=hash 0.5) (=hash 1/2)) (= (=hash 2.0) (=hash 2)) (= (=hash 4/2) (=hash 2))))"
  "#t
#t
(40000 3 3 40000 3)
(#t #t #t)
")
 ;; Strings and lists spread over a table's buckets too: their =hashes
 ;; mostly differ (Bugs06 L3).  Collections that are = hash alike.
 (hash-of-strings-and-lists
  "(define-method distinct-hashes (keyf)
  (bind ((seen (make <table>)))
    (for ((i 0 (+ i 1))) ((= i 40000)) (set! (element seen (=hash (keyf i))) #t))
    (size seen)))
(print (> (distinct-hashes (method (i) (format #f \"k~a\" i))) 39000))
(print (> (distinct-hashes (method (i) (list i i))) 39000))
(define-method fill-table (n keyf)
  (bind ((tb (make <table>)))
    (for ((i 0 (+ i 1))) ((= i n)) (set! (element tb (keyf i)) i))
    tb))
(define ts (fill-table 40000 (method (i) (format #f \"k~a\" i))))
(define tl (fill-table 40000 (method (i) (list i i))))
(print (list (size ts) (element ts \"k123\") (size tl) (element tl (vector 7 7))))
(print (list (= (=hash \"ab\") (=hash (vector #\\a #\\b))) (= (=hash '(1 2)) (=hash (vector 1 2)))
             (= (=hash '(1 . 2)) (=hash (cons 1 2)))))"
  "#t
#t
(40000 123 40000 7)
(#t #t #t)
")
 ;; rationalize answers the least integer, -2^62, for the float equal to it.
 (rationalize-least-integer
  "(print (rationalize -4.611686018427387904e18))
(print (rationalize -4.6116860184273874e18))"
  "-4611686018427387904
-4611686018427387392
")
 ;; map-as and concatenate-as make an instance of the class they are given:
 ;; no <empty-list> holds elements, and no <pair> is empty (chapter 12).
 (map-as-list-classes
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (map-as <empty-list> identity '(1)))))
(print (try (method () (concatenate-as <pair> '() '()))))
(print (try (method () (map-as <empty-list> identity '()))))
(print (try (method () (concatenate-as <pair> '(1) '()))))
(print (try (method () (as <empty-list> '(1)))))
(print (try (method () (as <pair> '()))))
(print (try (method () (map-as <pair> identity '()))))"
  "\"ERR: as: (1) cannot be converted to {the class <empty-list>}\"
\"ERR: as: () cannot be converted to {the class <pair>}\"
()
(1)
\"ERR: as: (1) cannot be converted to {the class <empty-list>}\"
\"ERR: as: () cannot be converted to {the class <pair>}\"
\"ERR: as: () cannot be converted to {the class <pair>}\"
")
 ;; Case mapping beyond ASCII is the same in both implementations, whatever
 ;; the host's C library says.
 (case-mapping-tables
  "(print (map (method (c) (as <integer> (as-uppercase (as <character> c)))) (list 955 8560 9424 8064 411 612 7305 42955 68944)))
(print (map (method (c) (as <integer> (as-lowercase (as <character> c)))) (list 923 8544 9398 8072 42956 68944 7305 8490 304)))"
  "(923 8560 9424 8064 411 612 7305 42955 68944)
(955 8544 9398 8072 42956 68944 7305 8490 304)
")
 ;; A dotted list is = to one with = elements and final tail (chapter 12),
 ;; so it hashes alike and can be a table key (chapter 9); and a circular
 ;; list has a hash too.
 (dotted-list-keys
  "(define t (make <table>))
(set! (element t (cons 'a 'b)) 1)
(print (element t (cons 'a 'b)))
(print (= (=hash '(1 . 2)) (=hash (cons 1 2))))
(print (= (=hash '(1 2 . 3)) (=hash (list* 1 2 3))))
(print (= (=hash '(1 2)) (=hash (vector 1 2))))
(set! (element t '(1 2 . 3)) 'x)
(print (element t (list* 1 2 3)))
(print (element t (list* 1 2 4) default: 'none))
(print (size t))
(define c (list 1 2 3))
(set! (cdr (cddr c)) c)
(print (= (=hash c) (=hash c)))"
  "1
#t
#t
#t
x
none
2
#t
")
 ;; A range's element at an index is computed, not walked to, and is
 ;; FROM + index * BY (chapter 12).
 (range-element-by-arithmetic
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (element (range from: 10 by: 5) 100000000))
(print (element (range from: 10 through: 0 by: -2) 3))
(print (element (range from: 1 through: 2 by: 1/4) 4))
(print (element (range from: 1 size: 3) 5 default: 'none))
(print (element (range from: 1 size: 3) -1 default: 'none))
(print (try (method () (element (range from: 1 size: 3) 3))))
(print (element (range from: 0.5 by: 0.25) 4))
(print (element (range from: 1 size: 3) 2.0 default: 'd))"
  "500000010
4
2
none
none
\"ERR: element: there is no element at the index 3\"
1.5
3
")
 ;; add, add! and add-new put no character above 255 into a <byte-string>
 ;; (chapter 12).
 (byte-string-add-checks-characters
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define lam (as <character> 955))
(print (try (method () (add \"ab\" lam))))
(print (try (method () (add! (make <byte-string> size: 1 fill: #\\a) lam))))
(print (try (method () (add-new \"ab\" lam))))
(print (add \"ab\" #\\c))"
  "\"ERR: a <byte-string> holds only 8-bit characters: #\\\\λ\"
\"ERR: a <byte-string> holds only 8-bit characters: #\\\\λ\"
\"ERR: a <byte-string> holds only 8-bit characters: #\\\\λ\"
\"cab\"
")
 ;; concatenate returns a new sequence, even of one argument (chapter 12).
 (concatenate-of-one-is-new
  "(define l (list 1 2))
(define s \"ab\")
(print (list (id? l (concatenate l)) (id? s (concatenate s)) (concatenate l) (concatenate s)))
(define v (vector 1 2))
(print (id? v (concatenate v)))"
  "(#f #f (1 2) \"ab\")
#f
")
 ;; curry, rcurry, always, compose, complement, disjoin and conjoin answer
 ;; methods (chapter 10), of #rest alone.
 (functional-operations-are-methods
  "(define fs (list (curry + 1) (rcurry - 1) (always 3) (compose list +) (complement odd?)
                 (disjoin odd? zero?) (conjoin odd? positive?)))
(do (method (f)
      (bind ((req rest keys (function-arguments f)))
        (print (list (instance? f <method>) (object-class f) (method-specializers f)
                     (applicable-method? f 1) req rest keys))))
    fs)
(print (list ((first fs) 2) ((second fs) 5) ((third fs)) ((element fs 3) 1 2)
             ((element fs 4) 2) ((element fs 5) 0) ((element fs 6) 1)))"
  "(#t {the class <method>} () #t 0 #t #f)
(#t {the class <method>} () #t 0 #t #f)
(#t {the class <method>} () #t 0 #t #f)
(#t {the class <method>} () #t 0 #t #f)
(#t {the class <method>} () #t 0 #t #f)
(#t {the class <method>} () #t 0 #t #f)
(#t {the class <method>} () #t 0 #t #f)
(3 4 3 (3) #t #t #t)
")
 ;; <stream> is abstract; *standard-output* is of an internal subclass;
 ;; only the library's streams can be printed to, and stream-contents takes
 ;; a string stream.
 (stream-classes
  "(define-macro try (e)
  `(print (handler-case ,e
            ((<error> condition: c)
             (apply format #f (condition-format-string c) (condition-format-arguments c))))))
(define-class <my> (<stream>))
(define-class <my2> (<string-stream>))
(print (object-class *standard-output*))
(print (subclass? (object-class *standard-error*) <stream>))
(print (make <my>))
(try (make <stream>))
(try (print 1 stream: (make <my>)))
(try (print 1 stream: (make <my2>)))
(try (stream-contents (make <my2>)))
(try (stream-contents *standard-output*))
(try (stream-contents 5))"
  "{the class <%fd-stream>}
#t
{stream}
\"cannot make an instance of this class: {the class <stream>}\"
\"not a stream: {stream}\"
\"not a stream: {stream}\"
\"stream-contents: not a string stream: {stream}\"
\"stream-contents: not a string stream: {stream}\"
\"stream-contents: not a string stream: 5\"
")
 ;; A set! of a library variable changes what the program's calls find,
 ;; not the library's own code, inlined or not.
 (library-keeps-its-functions
  "(define old-car car)
(set! car (method (x) 'my-car))
(print '(1 2))
(print (cons 3 4))
(print (reverse '(a b c)))
(print (car '(1 2)))
(set! car old-car)
(print (car '(1 2)))"
  "(1 2)
(3 . 4)
(c b a)
my-car
1
")
 ;; Printing a list nested more deeply than the interpreter's stack of
 ;; dynamic bindings would allow a binding at each level, through the
 ;; default print-object and a program's that changes escape? each level:
 ;; it is printed, or, past the stack (256 KB here), "the stack is
 ;; exhausted" is signalled and caught, in both implementations.
 (print-deeply-nested
  "(define-method printed-size (x)
  (handler-case (size (format #f \"~a\" x))
    ((<error> condition: c) (condition-format-string c))))
(define-method fits? (n x)
  (if (instance? x <integer>) (= x n) (= x \"the stack is exhausted\")))
(define deep (bind ((x '())) (dotimes (i 60000) (set! x (list x))) x))
(print (fits? 120002 (printed-size deep)))
(define-class <box> (<object>) (v init-keyword: v:))
(define-method print-object ((b <box>) stream escape?)
  (format stream \"[\") (print-object (list (v b)) stream (not escape?)) (format stream \"]\"))
(define boxes (bind ((x 0)) (dotimes (i 60000) (set! x (make <box> v: x))) x))
(print (fits? 240001 (printed-size boxes)))
(print 'after)"
  "#t
#t
after
")
 ;; floor/ and the rest of rationals are exact: only a quotient or a
 ;; remainder that does not fit is an error, and modulo and remainder need
 ;; no quotient (the user manual, chapter 8).
 (rational-division-exact
  "(define big 4611686018427387903)
(define-method qr (f) (bind ((q r (f))) (list q r)))
(print (list (qr (method () (floor/ big 5/2)))
             (qr (method () (ceiling/ big 5/2)))
             (qr (method () (round/ (- big) 5/2)))
             (qr (method () (truncate/ (- big) 5/2)))))
(print (qr (method () (floor/ 2305843009213693951/3 -5/7))))
(print (list (modulo big 5/2) (remainder (- big) 5/2) (modulo big 1/1000000)
             (modulo -7/3 2/5) (remainder -7/3 2/5)))
(print (list (qr (method () (round/ -5/2 1))) (qr (method () (round/ 7/3 -2/3)))))"
  "((1844674407370955161 1/2) (1844674407370955162 -2) (-1844674407370955161 -1/2) (-1844674407370955161 -1/2))
(-1076060070966390511 -8/21)
(1/2 -1/2 0 1/15 -1/3)
((-2 -1/2) (-4 -1/3))
")
 ;; append and list* build a long list without exhausting the stack, and
 ;; append shares its last list.
 (append-long-list
  "(define l (make <list> size: 300000 fill: 1))
(print (list (size (append l '(2))) (size (append l l '(2)))))
(print (list (append '()) (append '() '()) (append '(1) 2) (append '(1 2) '(3) '() '(4 . 5))))
(print (bind ((t '(3)) (y (append '(1 2) t))) (id? (cddr y) t)))
(print (list (list*) (list* 1) (list* '(1)) (list* 1 2) (list* 1 2 '(3 4))))
(print (size (apply list* (concatenate l '((2))))))
(print (handler-case (append (append l 3) '(2))
         ((<error> condition: c) (format #f \"~a\" c))))"
  "(300001 600001)
(() () (1 . 2) (1 2 3 4 . 5))
#t
(() 1 (1) (1 . 2) (1 2 3 4))
300001
\"3 is not an instance of {the class <list>}\"
")
 ;; A tiny float's numerator, and as of it, need not form its denominator,
 ;; which is beyond the floats (Revised^4 Report on Scheme, chapter 14).
 (tiny-float-parts
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"~a\" c))))
(print (list (numerator 1.0e-300) (numerator 1.0s-35) (numerator -0.75s0)
             (denominator 0.75) (numerator 0.0) (numerator -0.0) (numerator 1.0e19)))
(print (try (method () (denominator 1.0e-300))))
(print (try (method () (as <integer> 1.0e-300))))
(print (list (as <integer> 4.0e18) (as <integer> -2.0s0) (as <rational> -0.375s0)
             (as <rational> 4.336808689942018e-19) (as <ratio> 2.5)))"
  "(6032057205060441.0 6968983.0s0 -3.0s0 4.0 0.0 0.0 1.0e19)
\"arithmetic error: floating-point-overflow\"
\"as: 1.0e-300 cannot be converted to {the class <integer>}\"
(4000000000000000000 -2 -3/8 1/2305843009213693952 5/2)
")
 ;; A float key or member that is not a 63-bit rational, very small or
 ;; very large, is looked for without forming that rational.
 (float-keys-beyond-rationals
  "(print (list (element #(a b c) 1.0e-20 default: 'none) (element \"abc\" 1.0e-300 default: 'none)
             (element (as <stretchy-vector> '(a b c)) 1.0e-300 default: 'none)
             (element (as <deque> '(a b c)) 1.0e-300 default: 'none)
             (element #(a b c) 2.0) (element #(a b c) -0.0) (element #(a b c) 1.5 default: 'none)))
(print (list (member? 1.0e30 (range from: 0)) (member? 1.0e-20 (range from: 0 size: 3) test: =)
             (intersection (list 1.0e-20 2 1.0e30) (range from: 0))
             (member? -1.0e30 (range from: 0) test: =) (member? 1.0e30 (range from: 0 size: 5) test: =)))
(print (list (member? 1.0e30 (range from: 0 by: 1.0e29) test: =) (member? 1.0e-20 (range from: 0 by: 1.0e-20))
             (member? 1.0e-5 (range from: 0 by: 1/100000) test: =) (member? 0.5 (range from: 0 by: 1/4) test: =)))"
  "(none none none none c a none)
(#f #f (2) #f #f)
(#f #t #f #t)
")
 ;; A program's method on as-lowercase does not change how format reads its
 ;; directives (switched off at the end, for the interpreter's later cases).
 (format-directives-not-the-programs
  "(define on #t)
(define-method as-lowercase ((c (singleton #\\S))) (if on #\\a (next-method)))
(print (list (as-lowercase #\\S) (format #f \"x~Sy~A\" \"q\" 'r)))
(print (handler-case (error \"bad ~S\" \"z\") ((<error> condition: c) (format #f \"~a\" c))))
(set! on #f)
(print (list (as-lowercase #\\S) (format #f \"x~Sy\" \"q\")))"
  "(#\\a \"x\\\"q\\\"yr\")
\"bad \\\"z\\\"\"
(#\\s \"x\\\"q\\\"y\")
")
 ;; Chapter 12: strings compare lexicographically by binary< on their
 ;; characters, the program's method too.
 (string-compare-by-characters
  "(print (list (< \"B\" \"a\") (< \"ab\" \"abc\") (< \"abc\" \"ab\") (< \"\" \"a\") (> \"b\" \"a\")))
(define-method binary< ((a <character>) (b <character>))
  (< (as <integer> (as-lowercase a)) (as <integer> (as-lowercase b))))
(print (list (< \"B\" \"a\") (< \"ab\" \"abc\") (< \"abc\" \"ab\") (< \"aB\" \"Ab\") (< \"Ab\" \"aB\")))
(print (sort '(\"b\" \"A\" \"a\" \"B\")))"
  "(#t #t #f #t #t)
(#f #t #f #f #f)
(\"A\" \"a\" \"b\" \"B\")
")
 ;; A program's methods on binary+, binary< and binary= for two integers
 ;; are called by the operators, sort's default test and the comparison
 ;; of collections by their elements; the library's own counting and
 ;; indexing does not call them.  Switched off at the end, since the
 ;; interpreter runs every case in one image.
 (library-arithmetic-not-the-programs
  "(define on #t)
(define-method binary+ ((a <integer>) (b <integer>)) (if on 'sum (next-method)))
(define-method binary< ((a <integer>) (b <integer>)) (if on #f (next-method)))
(define-method binary= ((a <integer>) (b <integer>)) (if on #t (next-method)))
(print (list (+ 1 2) (apply + '(1 2)) (< 1 2) (> 2 1) (= 1 2) (min 3 4) (max 3 4)))
(print (list (size (list 1 2 3)) (concatenate \"ab\" \"cd\") (format #f \"~a\" 42)
             (element #(10 20 30) 2) (reverse \"abc\")))
(print (list (sort '(3 1 2)) (= (list 1 2) (list 3 4)) (= #(1 2) #(3 4))))
(print (handler-case (error \"bad ~a\" 7) ((<error> condition: c) (format #f \"~a\" c))))
(set! on #f)
(print (list (+ 1 2) (< 1 2) (= 1 2) (sort '(3 1 2)) (= (list 1 2) (list 3 4))))"
  "(sum sum #f #f #t 3 3)
(3 \"abcd\" \"42\" 30 \"cba\")
((3 1 2) #t #t)
\"bad 7\"
(3 #t #f (1 2 3) #f)
")
 ;; So for the library's comparisons with <, = and >, its zero? and
 ;; negative?, the max of its sizes, its methods inlined into the
 ;; program's code, and dotimes, which counts as chapter 8 says (Bugs06
 ;; C2).  Switched off at the end.
 (library-comparisons-not-the-programs
  "(define on #t)
(define count 0)
(define-method binary< ((a <integer>) (b <integer>)) (if on (next-method b a) (next-method)))
(define-method zero? ((i <integer>)) (if on (begin (set! count (+ count 1)) #f) (next-method)))
(define-method negative? ((i <integer>)) (if on (begin (set! count (+ count 1)) #t) (next-method)))
(define t1 (make <table>))
(for ((i 0 (+ i 1))) ((binary= i 50)) (set! (element t1 (* i 7)) i))
(define d (make <deque> size: 2))
(for ((i 0 (+ i 1))) ((binary= i 20)) (push-last d i))
(define n 0)
(dotimes (i 3) (set! n (+ n 1)))
(print (list (size t1) (element t1 21 default: 'missing) (size d) (last d)
             (reverse (vector 1 2 3)) n (empty? (vector)) (empty? \"\")
             (element (list 10 20 30) 2) (map identity (vector))))
(print (list count (< 1 2) (zero? 0) (negative? 5)))
(set! on #f)
(print (list (< 1 2) (zero? 0) (negative? 5)))"
  "(50 3 22 19 #(3 2 1) 3 #t #t 30 #())
(0 #f #f #t)
(#t #t #f)
")
 ;; Chapter 12: as-lowercase of a string is (map as-lowercase string), and
 ;; as-lowercase! (map-into string as-lowercase string); so for upper case.
 (string-case-by-characters
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (list (as-lowercase \"ABC\") (as-uppercase! (copy-sequence \"abc\"))))
(define-method as-lowercase ((c <character>)) (if (= c #\\A) #\\* (as <character> (+ 32 (as <integer> c)))))
(define-method as-uppercase ((c <character>)) (if (= c #\\a) 7 c))
(print (list (as-lowercase \"ABC\") (as-lowercase! (copy-sequence \"ABC\"))))
(print (try (method () (as-uppercase \"abc\"))))
(print (try (method () (as-uppercase! (copy-sequence \"abc\")))))
(print (as-uppercase (as <unicode-string> \"xyz\")))"
  "(\"abc\" \"ABC\")
(\"*bc\" \"*bc\")
\"ERR: a <byte-string> holds only 8-bit characters: 7\"
\"ERR: a <byte-string> holds only 8-bit characters: 7\"
\"xyz\"
")
 ;; A table's keys are compared with = (chapter 12): an <extended-float>
 ;; key is the same key as an integer or another float = to it.
 (table-extended-float-keys
  "(define e (as <extended-float> 2))
(define t (make <table>))
(set! (element t e) 1)
(print (list (element t 2 default: 'absent) (element t 2.0s0 default: 'absent) (element t 3 default: 'absent)))
(set! (element t 2) 9)
(print (list (size t) (element t e)))
(remove-key! t 2.0)
(print (size t))
(set! (element t 1/2) 'half)
(print (element t (as <extended-float> 0.5) default: 'absent))"
  "(1 1 absent)
(1 9)
0
half
")
 ;; An <extended-float> serves as a range's bound or step, its elements
 ;; then <extended-float>s, and as an index, as a <double-float> does.
 (extended-float-ranges-and-indices
  "(define x1 (as <extended-float> 1))
(define x2 (as <extended-float> 2))
(define r (range from: x2 up-to: 5))
(print (list r (size r) (as <list> r) (element r 1) (last r) (reverse r)))
(print (list (as <list> (range from: 0 by: x1 through: 3)) (as <list> (range from: 0 through: x2))
             (as <list> (range from: x2 by: 0 size: 2)) (copy-sequence r start: 1)))
(print (list (member? x2 r) (member? 2.0 r) (member? 2 r test: =) (member? x2 (range from: 0 through: 5) test: =)
             (= r (range from: 2 up-to: 5))))
(print (list (element #(a b c) x1) (element '(a b c) x1) (element \"abc\" x1)
             (element (range from: 0 through: 5) x2)
             (bind ((v (vector 1 2 3))) (set! (element v x1) 'z) v)
             (replace-subsequence! (vector 1 2 3) #(9) start: x1)))"
  "({range 2.0l0 by 1 size 3} 3 (2.0l0 3.0l0 4.0l0) 3.0l0 4.0l0 {range 4.0l0 by -1 size 3})
((0.0l0 1.0l0 2.0l0 3.0l0) (0 1 2) (2.0l0 2.0l0) {range 3.0l0 by 1 size 2})
(#t #f #t #t #t)
(b b #\\b 2 #(1 z 3) #(1 9 3))
")
 ;; A deque's iteration state is the index of its element; size and
 ;; element on deques, and size on tables and arrays, need no walk.
 (deque-table-array-sizes
  "(define d (make <deque>))
(dotimes (i 20000) (push-last d i))
(dotimes (i 5) (push d (- -1 i)))
(print (list (size d) (element d 0) (element d 20004) (element d 1.0) (element d 20005 default: 'none)))
(define n 0)
(while (> (size d) 2) (pop d) (set! n (+ n 1)))
(print (list n (as <list> d) (pop-last d) (size d)))
(define f (as <deque> '(a b c)))
(print (list (initial-state f) (next-state f 1) (next-state f 2) (final-state f) (previous-state f 0)))
(set! (current-element f 1) 'x)
(print (list f (remove! (as <deque> '(1 2 1 2 1)) 1 count: 2) (reverse! (as <deque> '(1 2 3)))))
(define t (make <table>))
(dotimes (i 2000) (set! (element t i) i))
(dotimes (i 500) (remove-key! t i))
(remove-key! t 'absent)
(set! (element t 1000) 'again)
(print (list (size t) (size (make <array> dimensions: '(3 4))) (size (make <array> dimensions: '()))))
(define sv (as <stretchy-vector> '(a b c)))
(set! (size sv) 5)
(set! (size sv) 5)
(add! sv 'x)
(set! (size sv) 2)
(print (list sv (size sv)))"
  "(20005 -5 19999 -4 none)
(20003 (19998 19999) 19999 1)
(0 2 #f 2 #f)
({<deque> a x c} {<deque> 2 2 1} {<deque> 3 2 1})
(1500 12 1)
({<stretchy-vector> a b} 2)
")
 ;; A range of floats holds origin + k * by, so member?, reverse,
 ;; copy-sequence, reverse!, = and intersection agree with element
 ;; (chapter 12).
 (float-range-steps
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define r (range from: 0.0 by: 0.1 size: 10))
(print (member? (element r 3) r))
(print (every? (method (x) (member? x r)) r))
(print (try (method () (intersection r r))))
(print (as <list> (try (method () (intersection r r)))))
(define r20 (range from: 0.0 by: 0.1 size: 20))
(print (as <list> (reverse r20)))
(print (= (as <list> (reverse r20)) (reverse (as <list> r20))))
(print (as <list> (copy-sequence r20 start: 3)))
(print (= (as <list> (copy-sequence r20 start: 3)) (copy-sequence (as <list> r20) start: 3)))
(print (reverse r20))
(print (copy-sequence r20 start: 3 end: 7))
(print (= (reverse (reverse r20)) r20))
(define rr (copy-sequence r20))
(reverse! rr)
(print (= rr (reverse r20)))
(print (as <list> rr))
(print (member? 0.30000000000000004 (reverse r20)))
(print (member? 0.3 (reverse r20)))
(print (member? 0.3 r20 test: =))
(print (member? 3 (range from: 0.0 by: 1.0 size: 5)))
(print (member? 3 (range from: 0.0 by: 1.0 size: 5) test: =))
(print (member? 3.0 (range from: 0 by: 1 size: 5)))
(print (member? 3.0 (range from: 0 by: 1 size: 5) test: =))
(define u (range from: 0.0 by: 0.1))
(print (member? (element u 1000) u))
(print (element (copy-sequence u start: 5) 2))
(print (= (copy-sequence u start: 5) (copy-sequence u start: 5)))
(print (= (copy-sequence u start: 5) (range from: (element u 5) by: 0.1)))
(print (as <list> (intersection (copy-sequence r20 start: 2) (range from: 0.0 by: 0.2 size: 10) test: =)))
(print (as <list> (intersection (range from: 0 size: 5) (range from: 0.0 by: 1.0 size: 5) test: =)))
(print (intersection (range from: 0 size: 5) (range from: 0.0 by: 1.0 size: 5)))
(print (as <list> (reverse (range from: 1 by: 2 size: 4))))
(print (reverse (range from: 1 by: 2 size: 4)))
(print (copy-sequence (range from: 1 by: 2 size: 4) start: 1))
(print (= (copy-sequence r20 start: 3) (as <list> (copy-sequence r20 start: 3))))
(print (try (method () (intersection (range from: 0.0 by: 0.1 size: 30) (vector 0.0 0.1 0.30000000000000004)))))
(print (size (reverse r20)))
(print (last (reverse r20)))"
  "#t
#t
{range 0.0 by 0.1 size 10}
(0.0 0.1 0.2 0.30000000000000004 0.4 0.5 0.6000000000000001 0.7000000000000001 0.8 0.9)
(1.9000000000000001 1.8 1.7000000000000002 1.6 1.5 1.4000000000000001 1.3 1.2000000000000002 1.1 1.0 0.9 0.8 0.7000000000000001 0.6000000000000001 0.5 0.4 0.30000000000000004 0.2 0.1 0.0)
#t
(0.30000000000000004 0.4 0.5 0.6000000000000001 0.7000000000000001 0.8 0.9 1.0 1.1 1.2000000000000002 1.3 1.4000000000000001 1.5 1.6 1.7000000000000002 1.8 1.9000000000000001)
#t
{range 1.9000000000000001 by -0.1 size 20}
{range 0.30000000000000004 by 0.1 size 4}
#t
#t
(1.9000000000000001 1.8 1.7000000000000002 1.6 1.5 1.4000000000000001 1.3 1.2000000000000002 1.1 1.0 0.9 0.8 0.7000000000000001 0.6000000000000001 0.5 0.4 0.30000000000000004 0.2 0.1 0.0)
#t
#f
#f
#f
#t
#f
#t
#t
0.7000000000000001
#t
#f
(0.2 0.4 0.6000000000000001 0.8 1.0 1.2000000000000002 1.4000000000000001 1.6 1.8)
(0 1 2 3 4)
{range 0 by 1 size 0}
(7 5 3 1)
{range 7 by -2 size 4}
{range 3 by 2 size 3}
#t
(0.0 0.1 0.30000000000000004)
20
0.0
")
 ;; ... of <single-float>s and <extended-float>s too, a zero step, a
 ;; <ratio> start with a float step, and ranges whose elements are
 ;; not in steps of each other.
 (float-range-steps-2
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define e (range from: (as <extended-float> 0) by: (as <extended-float> 0.1) size: 6))
(print (map object-class (as <list> e)))
(print (as <list> (reverse e)))
(print (map object-class (as <list> (reverse e))))
(print (member? (element e 3) (reverse e)))
(print (member? (element e 3) (copy-sequence e start: 2)))
(print (reverse e))
(define s (range from: 0.0s0 by: 0.1s0 size: 6))
(print (as <list> (reverse s)))
(print (member? (element s 3) (reverse s)))
(print (member? (element s 3) s))
(print (intersection s (reverse s)))
(print (as <list> (intersection s (reverse s))))
(define z (range from: 0.5 by: 0.0 size: 3))
(print (reverse z))
(print (as <list> (copy-sequence z start: 1)))
(print (member? 0.5 (reverse z)))
(print (try (method () (intersection (range from: 0.0 by: 0.1) (range from: 0.0 by: 0.2)))))
(define m (range from: 1 by: 0.5 size: 5))
(print (as <list> (reverse m)))
(print (member? 2 m test: =))
(print (member? 2.0 (reverse m)))
(define r (range from: 0.0 by: 0.1 size: 10))
(define rr (reverse r))
(reverse! rr)
(print (= rr r))
(print (as <list> (copy-sequence (reverse r) start: 2 end: 5)))
(print (as <list> (reverse (copy-sequence (reverse r) start: 2 end: 5))))
(print (try (method () (intersection r (range from: 0.0 by: 0.30000000000000004 size: 4) test: =))))
(print (= (range from: 0.0 by: 0.1 size: 3) (copy-sequence r end: 3)))"
  "({the class <extended-float>} {the class <extended-float>} {the class <extended-float>} {the class <extended-float>} {the class <extended-float>} {the class <extended-float>})
(0.5l0 0.4l0 0.30000000000000004l0 0.2l0 0.1l0 0.0l0)
({the class <extended-float>} {the class <extended-float>} {the class <extended-float>} {the class <extended-float>} {the class <extended-float>} {the class <extended-float>})
#t
#t
{range 0.5l0 by -0.1l0 size 6}
(0.5s0 0.4s0 0.3s0 0.2s0 0.1s0 0.0s0)
#t
#t
{range 0.0s0 by 0.1s0 size 6}
(0.0s0 0.1s0 0.2s0 0.3s0 0.4s0 0.5s0)
{range 0.5 by -0.0 size 3}
(0.5 0.5)
#t
\"ERR: intersection: unbounded ranges of floats: {range 0.0 by 0.1} {range 0.0 by 0.2}\"
(3.0 2.5 2.0 1.5 1.0)
#t
#t
#t
(0.7000000000000001 0.6000000000000001 0.5)
(0.5 0.6000000000000001 0.7000000000000001)
{range 0.0 by 0.30000000000000004 size 3}
#t
")
 ;; imag-part of any real is the integer 0 (chapter 14).
 (imag-part-of-a-real
  "(print (list (imag-part 2.5) (imag-part 1.5s0) (imag-part 3)))"
  "(0 0 0)
")
 ;; slot-descriptor of a function that is not a getter of the object's
 ;; class is #f (chapter 6).
 (slot-descriptor-of-a-non-getter
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (slot-descriptor (make <table>) car))))
(print (try (method () (slot-descriptor 5 5))))"
  "#f
#f
")
 ;; A <string> made of a character above 255 is a <unicode-string>, by
 ;; as, map-as, concatenate-as and make with fill: (chapter 12).
 (wide-characters-make-unicode-strings
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (list (quote err) (format #f \"~a\" c)))))
(define c300 (as <character> 300))
(define-method show (s) (if (instance? s <string>) (list (object-class s) (size s) (as <integer> (element s 0))) s))
(print (show (try (method () (as <string> (list c300))))))
(print (show (try (method () (as <string> (list #\\a c300))))))
(print (show (try (method () (concatenate-as <string> \"a\" (list c300))))))
(print (show (try (method () (map-as <string> (method (x) c300) '(1 2))))))
(print (show (try (method () (make <string> size: 2 fill: c300)))))
(print (show (try (method () (as <string> '(#\\a #\\b))))))
(print (show (try (method () (make <string> size: 2)))))
(print (show (try (method () (concatenate \"a\" (list c300))))))
(print (show (try (method () (concatenate-as <byte-string> \"a\" (list c300))))))
(print (show (try (method () (as <unicode-string> '(#\\a))))))
(define s (make <string> size: 2 fill: #\\a))
(print (show (try (method () (set! (element s 0) c300) s))))
(define-method show2 (s) (if (instance? s <string>) (list (object-class s) (size s)) s))
(print (show2 (try (method () (as <string> (list c300 5))))))
(print (show2 (try (method () (as <string> (list 5 c300))))))
(print (show2 (try (method () (as <string> '(5))))))
(print (show2 (try (method () (make <string> size: 2 fill: 5)))))
(print (show2 (try (method () (map-as <string> (method (x) x) (list c300 'a))))))
(print (show2 (try (method () (as <string> (vector #\\a c300))))))
(print (show2 (try (method () (as <string> (range from: 1 size: 2))))))
(print (show2 (try (method () (concatenate-as <string> (vector c300) \"abc\")))))
(print (show2 (try (method () (make <string> size: 2 fill: c300 bogus: 3)))))
(print (show2 (try (method () (make <string> fill: c300)))))"
  "({the class <unicode-string>} 1 300)
({the class <unicode-string>} 2 97)
({the class <unicode-string>} 2 97)
({the class <unicode-string>} 2 300)
({the class <unicode-string>} 2 300)
({the class <byte-string>} 2 97)
({the class <byte-string>} 2 32)
(err \"a <byte-string> holds only 8-bit characters: #\\\\Ĭ\")
(err \"a <byte-string> holds only 8-bit characters: #\\\\Ĭ\")
({the class <unicode-string>} 1 97)
(err \"a <byte-string> holds only 8-bit characters: #\\\\Ĭ\")
(err \"a string holds only characters: 5\")
(err \"a string holds only characters: 5\")
(err \"a <byte-string> holds only 8-bit characters: 5\")
(err \"make: a <byte-string> holds only 8-bit characters: 5\")
(err \"a string holds only characters: a\")
({the class <unicode-string>} 2)
(err \"a <byte-string> holds only 8-bit characters: 1\")
({the class <unicode-string>} 4)
({the class <unicode-string>} 2)
({the class <unicode-string>} 0)
")
 ;; A float too small to represent reads as zero (chapter 14).
 (tiny-float-reads-as-zero
  "(print (list 1e-400 (object-class 1e-400) (object-class 1.0l0) 1.5s38))"
  "(0.0 {the class <double-float>} {the class <extended-float>} 1.5s38)
")
 ;; ... but one too large for its format, or a ratio over 0, is not a
 ;; number the reader accepts.
 (float-too-large-to-read
  "(print (quote 1e400))"
  ""
  :compile-error "Bad number in Dylan input: 1e400")
 (ratio-over-zero-not-read
  "(print (quote -1/0))"
  ""
  :compile-error "Bad number in Dylan input: -1/0")
 ;; The library's errors are worded alike in both implementations
 ;; (chapter 11): concatenate-as, replace-subsequence!, make of
 ;; <singleton>, slot-initialized?, as <range>, slot-value of a virtual
 ;; slot, and current-element and its setter where no method applies.
 (library-error-messages
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (concatenate-as <range> '(1) '(2)))))
(print (try (method () (replace-subsequence! (vector 1 2 3) #(a b) start: 2))))
(print (try (method () (make <singleton>))))
(define-class <v> (<object>) (vs allocation: virtual) (s init-value: 1))
(define-method vs ((x <v>)) 1)
(define obj (make <v>))
(print (try (method () (slot-initialized? obj car))))
(print (try (method () (as <range> '(0 1 3)))))
(define r (range from: 0 size: 3))
(print (try (method () (set! (current-element r (initial-state r)) 5))))
(print (try (method () (slot-value obj (slot-descriptor obj vs)))))
(print (try (method () (current-element '(1) 'bogus))))
(print (try (method () (condition-format-string (make <simple-warning> format-string: \"w~a\" format-arguments: '(1))))))
(print (try (method () (condition-format-string (make <simple-restart>)))))"
  "\"ERR: concatenate-as: the class is not a mutable sequence: {the class <range>}\"
\"ERR: replace-subsequence!: the sequence is too short\"
\"ERR: make: a <singleton> needs object:\"
\"ERR: slot-initialized?: the getter does not read a slot of the object: {instance of <v>}\"
\"ERR: as: the elements of (0 1 3) are not in steps\"
\"ERR: no applicable method for (setter current-element)\"
\"ERR: slot-value: a virtual slot has no storage: {slot vs}\"
\"ERR: no applicable method for current-element\"
\"w~a\"
\"ERR: no applicable method for condition-format-string\"
")
 ;; The exponent marker l makes an <extended-float> (chapter 14), so
 ;; one printed and read again is itself, in arithmetic, quoted
 ;; data, case, tables and dispatch.
 (extended-float-literals
  "(define e 1.5l0)
(print (list e (object-class e) (object-class 2l3) -0.25L0))
(print (= e (as <extended-float> 1.5)))
(print (id? e 1.5l0))
(print (list (+ e 1) (* e 2.0) (object-class (+ e 1.0s0))))
(print '(1.5l0 #(2.5l0)))
(print (object-class (car '(1.5l0))))
(define-method f ((x <extended-float>)) 'ext)
(define-method f ((x <double-float>)) 'dbl)
(print (list (f 1.5l0) (f 1.5d0) (f 1.5)))
(print (case 1.5l0 ((1.5l0) 'same) (else: 'other)))
(print (format #f \"~a ~s\" 1.5l0 1.0l20))
(print (id? 1.5l0 1.5l0))
(print (list (= 1.5l0 1.5) (< 1.0l0 2) (object-class (- 1.0l0))))
(define t (make <table>))
(set! (element t 2.5l0) 'x)
(print (element t 2.5l0 default: 'none))
(print (member? 2.5l0 (list 1 2.5l0)))
(print (list 1.0l300 4.9406564584124654l-324 0.1l0 (as <double-float> 0.1l0)))
(define-method g (x) (+ x 0.5l0))
(print (g 1))"
  "(1.5l0 {the class <extended-float>} {the class <extended-float>} -0.25l0)
#t
#t
(2.5l0 3.0l0 {the class <extended-float>})
(1.5l0 #(2.5l0))
{the class <extended-float>}
(ext dbl dbl)
same
\"1.5l0 1.0l20\"
#t
(#t #t {the class <extended-float>})
x
(2.5l0)
(1.0l300 5.0l-324 0.1l0 0.1)
1.5l0
")
 ;; ... and a singleton of one is any extended float of its value.
 (extended-float-literal-singletons
  "(define-method sx ((x (singleton 1.5l0))) 'single)
(define-method sx ((x <object>)) 'other)
(print (list (sx 1.5l0) (sx (as <extended-float> 1.5)) (sx 1.5) (sx 2.5l0)))
(print (select 1.5l0 = ((1.5) 'eq) (else: 'ne)))
(print (list 1.5l0 '1.5L0 -2l-3 +3.L0))
(define-method s2 ((x (singleton 2.5l0))) 'first)
(define-method s2 ((x (singleton 2.5l0))) 'second)
(define-method s2 ((x <object>)) 'other)
(print (list (s2 2.5l0) (s2 (+ 2.0l0 0.5)) (size (generic-function-methods s2))))
(print (list (sx (- 1.5l0)) (sx -0.0l0) (sx 1.5d0)))"
  "(single single other other)
eq
(1.5l0 1.5l0 -0.002l0 3.0l0)
(second second 2)
(other other other)
")
 ;; as returns an object already an instance of the class unchanged (chapter
 ;; 11): a deque, or an instance of a program's subclass of <deque>.
 (as-deque-of-a-deque
  "(define d (make <deque>))
(push d 1)
(print (id? (as <deque> d) d))
(define-class <my-dq> (<deque>))
(define m (make <my-dq>))
(push m 2)
(print (id? (as <deque> m) m))
(print (as <deque> '(1 2 3)))
(print (id? (as <deque> '(1 2)) '(1 2)))"
  "#t
#t
{<deque> 1 2 3}
#f
")
 ;; write, display, write-line, newline and pp take #key stream (chapter 6:
 ;; an argument they do not accept is an error), and make of <string-stream>
 ;; takes no init-keyword.
 (output-functions-check-keywords
  "(define-method try (f)
  (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (display \"ab\" 'x))))
(print (try (method () (display \"ab\" foo: 1))))
(print (try (method () (write \"X\" 5))))
(print (try (method () (write \"X\" bogus: 1))))
(print (try (method () (write-line \"Z\" 5))))
(print (try (method () (newline 5))))
(print (try (method () (newline foo: 1))))
(print (try (method () (pp '(1) foo: 1))))
(print (try (method () (make <string-stream> foo: 1))))
(print (try (method () (make <string-stream> 1))))
(bind ((s (make <string-stream>)))
  (display \"ok\" stream: s)
  (write \"w\" stream: s)
  (newline stream: s)
  (write-line 1 stream: s)
  (pp '(a) stream: s)
  (print (stream-contents s)))"
  "\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: keyword argument not accepted: foo:\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: keyword argument not accepted: bogus:\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: keyword argument not accepted: foo:\"
\"ERR: keyword argument not accepted: foo:\"
\"ERR: keyword argument not accepted: foo:\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ok\\\"w\\\"
1
(a)
\"
")
 ;; sort! sorts a mutable sequence in place (chapter 12), a program's own
 ;; without class-for-copy among them, and answers it.
 (sort!-of-a-program-sequence
  "(define-class <box-seq> (<mutable-sequence>) (items init-keyword: items: init-value: '()))
(define-method initial-state ((s <box-seq>)) (if (empty? (items s)) #f (items s)))
(define-method next-state ((s <box-seq>) (st <pair>)) (if (empty? (cdr st)) #f (cdr st)))
(define-method current-element ((s <box-seq>) (st <pair>)) (car st))
(define-method (setter current-element) ((s <box-seq>) (st <pair>) v) (set! (car st) v))
(define-method copy-state ((s <box-seq>) (st <pair>)) st)
(define b (make <box-seq> items: (list 3 1 2)))
(define r (sort! b))
(print (list (items b) (id? r b)))
(sort! b test: >)
(print (items b))
(define l (list 5 4 6))
(print (sort! l))
(define v (vector 2 3 1))
(print (list (sort! v) v))"
  "((1 2 3) #t)
(3 2 1)
(4 5 6)
(#(1 2 3) #(1 2 3))
")
 ;; Collections are = when they have the same keys and = elements of each
 ;; (chapter 9): a key of one is looked up in the other, as the table's own
 ;; test finds it -- in time linear in their size.
 (table-equality-by-lookup
  "(define-method tbl (n)
  (bind ((t (make <table>)))
    (for ((i 0 (+ i 1))) ((= i n) t) (set! (element t i) (* i i)))))
(define a (tbl 20000))
(define b (tbl 20000))
(print (= a b))
(set! (element b 7) 0)
(print (= a b))
(define c (make <table>))
(define d (make <table>))
(set! (element c 1.0) 'x)
(set! (element d 1) 'x)
(print (= c d))
(print (= (tbl 3) (vector 0 1 4)))
(print (= (vector 0 1 4) (tbl 3)))"
  "#t
#f
#t
#t
#t
")
 ;; What concatenate and concatenate-as join are sequences (chapter 12): a
 ;; symbol or a number among them is an error.
 (concatenate-takes-sequences
  "(define-method try (f)
  (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (concatenate \"ab\" 'xy))))
(print (try (method () (concatenate \"ab\" 5))))
(print (try (method () (concatenate '(1) \"c\" 5))))
(print (try (method () (concatenate (vector 1) 'q))))
(print (try (method () (concatenate (range from: 1 size: 2) 'q))))
(print (try (method () (concatenate (make <deque>) 'q))))
(print (try (method () (concatenate (make <stretchy-vector>) 'q))))
(print (try (method () (concatenate-as <deque> '(1) 5))))
(print (try (method () (concatenate-as <list> '(1) 'r))))
(print (try (method () (concatenate-as <integer> '(1) 'r))))
(print (try (method () (concatenate \"ab\" (range from: 1)))))
(print (try (method () (concatenate \"ab\" \"cd\" '(#\\e)))))
(print (try (method () (concatenate-as <vector> '(1) \"x\" (vector 2)))))"
  "\"ERR: concatenate: not a sequence: xy\"
\"ERR: concatenate: not a sequence: 5\"
\"ERR: concatenate: not a sequence: 5\"
\"ERR: concatenate: not a sequence: q\"
\"ERR: concatenate: not a sequence: q\"
\"ERR: concatenate: not a sequence: q\"
\"ERR: concatenate: not a sequence: q\"
\"ERR: concatenate-as: not a sequence: 5\"
\"ERR: concatenate-as: not a sequence: r\"
\"ERR: concatenate-as: the class is not a mutable sequence: {the class <integer>}\"
\"ERR: concatenate: the range is unbounded\"
\"abcde\"
#(1 #\\x 2)
")
 ;; compose (chapter 17): the last function takes the arguments and the
 ;; first's values are the result; 300,000 functions are composed in linear
 ;; time.
 (compose-of-many-functions
  "(define-method many (n f)
  (for ((i 0 (+ i 1)) (l '() (cons f l))) ((= i n) l)))
(define inc (method (x) (+ x 1)))
(print ((apply compose (many 300000 inc)) 0))
(print ((compose inc) 5))
(print ((compose list (method (a b) (+ a b))) 1 2))
(print ((compose (method (x) (* x 10)) inc (method (#rest r) (size r))) 'a 'b 'c))
(bind ((#rest vs ((compose (method (x) (values x (* x 2))) inc) 4))) (print vs))
(print ((compose list) 1 2))"
  "300000
6
(3)
40
(5 10)
(1 2)
")
 ;; A #key parameter does not spell its keyword, so as may; a variable's
 ;; name is a symbol the program spells (chapter 15; Bugs04 B9).
 (symbols-spelled-as-read
  "(define-method kc (#key foo) foo)
(print FOO:)
(define-method kd (#key quux) quux)
(print (as <keyword> \"QUUX\"))
(define-generic-function ge (#key Bar))
(print (as <keyword> \"BAR\"))
(define-method fq (Pqr) Pqr)
(print (as <symbol> \"PQR\"))
(define abc 1)
(print (as <symbol> \"ABC\"))
(print (handler-case (kc foo: 1 Zork: 2) ((<error> condition: c) (format #f \"~a\" c))))"
  "FOO:
QUUX:
BAR:
Pqr
abc
\"keyword argument not accepted: Zork:\"
")
 ;; remove-duplicates! on a deque or stretchy vector, a program's subclass
 ;; too, works in place, as remove! does (Bugs04 B10).
 (remove-duplicates-in-place
  "(define-class <my-deque> (<deque>))
(define-class <my-sv> (<stretchy-vector>))
(for-each ((d (list (as <deque> '(1 2 1 3 2 4)) (as <stretchy-vector> '(1 2 1 3 2 4))
                    (make <my-deque>) (make <my-sv>) (as <deque> '()) (as <stretchy-vector> '(5)))))
          ()
  (when (instance? d <my-deque>) (for-each ((e '(3 3 1 3))) () (push-last d e)))
  (when (instance? d <my-sv>) (for-each ((e '(3 3 1 3))) () (add! d e)))
  (bind ((r (remove-duplicates! d)))
    (print (list (id? r d) (as <list> r) (size d) (object-class r) (first r default: #f)))))
(bind ((d (as <deque> '(1 2 11 12 3 21))))
  (print (list (id? d (remove-duplicates! d test: (method (a b) (= (modulo a 10) (modulo b 10))))) (as <list> d))))
(bind ((v (as <stretchy-vector> '(1 2 11 12 3 21))))
  (print (list (id? v (remove-duplicates! v test: (method (a b) (= (modulo a 10) (modulo b 10))))) (as <list> v))))
(bind ((v (as <stretchy-vector> '(1 2 1))))
  (remove-duplicates! v) (add! v 9) (push (as <deque> '(1 1)) 0) (print (as <list> v)))
(print (handler-case (remove-duplicates! (as <deque> '(1 1)) bad: 1) ((<error> condition: c) (format #f \"ERR: ~a\" c))))"
  "(#t (1 2 3 4) 4 {the class <deque>} 1)
(#t (1 2 3 4) 4 {the class <stretchy-vector>} 1)
(#t (3 1) 2 {the class <my-deque>} 3)
(#t (3 1) 2 {the class <my-sv>} 3)
(#t () 0 {the class <deque>} #f)
(#t (5) 1 {the class <stretchy-vector>} 5)
(#t (1 2 3))
(#t (1 2 3))
(1 2 9)
\"ERR: keyword argument not accepted: bad:\"
")
 ;; The library's print-object methods answer the object they print, as in
 ;; the Common Lisp implementation (Bugs04 B11).
 (print-object-answers-object
  "(define-class <pt> (<object>))
(define-class <mysym> (<symbol>))
(define-class <pt2> (<object>))
(define-method print-object ((p <pt2>) stream escape?) (format stream \"{pt2}\") 'mine)
(define s (make <string-stream>))
(for-each ((x (list 'sym foo: 5 1.5 \"str\" #\\a '(1 2) '() #t #f (vector 1) (range from: 0 size: 3)
                    (make <table>) <pt> (make <pt>) car print (singleton 3) (make <simple-error> format-string: \"e\")
                    (as <deque> '(1)) (make <array> dimensions: '(1 1)) 1/2 *standard-output*
                    (make <mysym>) (make <pt2>) (first (slot-descriptors <pt2>) default: 'none)
                    (as <stretchy-vector> '(1)) (make <generic-function> required: 1) (method (x) x))))
          ()
  (bind ((a (print-object x s #t)) (b (print-object x s #f)) (c (print-object x *standard-output* #t)))
    (newline)
    (print (list (id? a x) (id? b x) (id? c x) (if (id? a x) 'same a)))))"
  "sym
(#t #t #t same)
foo:
(#t #t #t same)
5
(#t #t #t same)
1.5
(#t #t #t same)
\"str\"
(#t #t #t same)
#\\a
(#t #t #t same)
(1 2)
(#t #t #t same)
()
(#t #t #t same)
#t
(#t #t #t same)
#f
(#t #t #t same)
#(1)
(#t #t #t same)
{range 0 by 1 size 3}
(#t #t #t same)
{table}
(#t #t #t same)
{the class <pt>}
(#t #t #t same)
{instance of <pt>}
(#t #t #t same)
{method car}
(#t #t #t same)
{the generic function print}
(#t #t #t same)
{singleton 3}
(#t #t #t same)
e
(#t #t #t same)
{<deque> 1}
(#t #t #t same)
{<array> #f}
(#t #t #t same)
1/2
(#t #t #t same)
{stream}
(#t #t #t same)
{instance of <mysym>}
(#t #t #t same)
{pt2}
(#f #f #f mine)
none
(#t #t #t same)
{<stretchy-vector> 1}
(#t #t #t same)
{an anonymous generic function}
(#t #t #t same)
{an anonymous method}
(#t #t #t same)
")
 ;; The library's errors are worded alike in both implementations: a
 ;; bad iteration state, a bad count:, an argument that is not a class
 ;; or slot descriptor, an unbound name with an @ in it.
 (library-errors-worded-alike
  "(define-method try (f)
  (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (format #f \"~a\" (make <simple-error> format-string: \"a\" format-arguments: 7)))))
(print (try (method () (for-each ((x '(1)) (y 5)) () 1))))
(print (try (method () (do list '(1) 5))))
(print (try (method () (next-state '(1 2 3) 5))))
(print (try (method () (current-element (range from: 0) 'x))))
(print (try (method () (current-key (make <table>) 'x))))
(print (try (method () (map-as <array> + '(1 2)))))
(print (try (method () (remove '(1 2 3) 1 count: 'x))))
(print (try (method () (find-key '(1 2 3) odd? skip: #f))))
(print (try (method () (apply 5))))
(print (try (method () (format 5 6))))
(print (try (method () (all-superclasses 5))))
(print (try (method () (direct-subclasses 5))))
(print (try (method () (subclass? 5 6))))
(print (try (method () (slot-getter 5))))
(print (try (method () (init-value 5))))
(print (try (method () x@y)))
(print (try (method () ((setter q@r) 1))))"
  "\"ERR: no applicable method for initial-state\"
\"ERR: no applicable method for key-sequence\"
\"ERR: no applicable method for key-sequence\"
\"ERR: no applicable method for next-state\"
\"ERR: no applicable method for current-element\"
\"ERR: no applicable method for current-key\"
\"ERR: make: <array> requires dimensions:\"
\"ERR: no applicable method for binary<\"
\"ERR: no applicable method for binary<\"
\"ERR: wrong number of arguments (1)\"
\"ERR: format: not a string: 6\"
\"ERR: not a class: 5\"
\"ERR: not a class: 5\"
\"ERR: not a class: 5\"
\"ERR: not a slot descriptor: 5\"
\"ERR: not a slot descriptor: 5\"
\"ERR: the variable x@y@dylan-user has no value\"
\"ERR: the variable (setter q@r)@dylan-user has no value\"
")
 ;; An instance of a program's subclass of <number> is not a number the
 ;; runtime made: it prints as any other instance does, in an error's
 ;; message too.
 (number-subclass-instance-printed
  "(define-class <v2> (<number>))
(define-class <v3> (<number>))
(print (make <v2>))
(print (handler-case (+ 1 (make <v2>)) ((<error> condition: c) (format #f \"~a\" c))))
(define-method print-object ((x <v3>) s e) (format s \"v3!\") x)
(print (make <v3>))
(print (list 1 1/2 2.5 -7))"
  "{instance of <v2>}
\"not a number: {instance of <v2>}\"
v3!
(1 1/2 2.5 -7)
")
 ;; map-into stops when the target or a source runs out (chapter 12), the
 ;; procedure called once for each element replaced: the sources may all
 ;; be unbounded.
 (map-into-unbounded-sources
  "(define n 0)
(define-method f (x) (set! n (+ n 1)) x)
(print (map-into (vector 1 2 3) f (range from: 0)))
(print n)
(print (map-into (list 1 2 3) + (range from: 0) (range from: 100)))
(print (map-into \"abc\" (method (i) (as <character> (+ i 65))) (range from: 0)))
(print (map-into (as <deque> (list 1 2)) - (range from: 5)))
(print (map-into (as <stretchy-vector> (list 1 2)) - (range from: 5)))
(print (map-into (vector) - (range from: 5)))
(define v (vector 1 2 3))
(print (map-into v (method (a) (* a 10)) v))"
  "#(0 1 2)
3
(100 102 104)
\"ABC\"
{<deque> -5 -6}
{<stretchy-vector> -5 -6}
#()
#(10 20 30)
")
 ;; map-into stores each value before calling the procedure for the next
 ;; (chapter 12, map-into1), so the procedure sees the elements of the
 ;; target already replaced, and an exit leaves those it replaced
 ;; (Bugs07 B3).
 (map-into-stores-as-it-goes
  "(define v (vector 1 2 3))
(print (map-into v (method (x) (+ x (element v 0))) v))
(define l (list 1 2 3))
(print (map-into l (method (x) (+ x (first l))) l))
(define w (vector 0 0 0))
(print (map-into w (method (x) (+ x (reduce + 0 w))) '(1 1 1)))
(define u (vector 1 2 3))
(print (bind-exit (k) (map-into u (method (x) (if (= x 2) (k 'exited) (* x 10))) u)))
(print u)"
  "#(2 4 5)
(2 4 5)
#(1 2 4)
exited
#(10 2 3)
")
 ;; subsequence-position reads its pattern as far as the sequence goes:
 ;; an unbounded pattern is not in a bounded sequence.
 (subsequence-position-unbounded-pattern
  "(print (subsequence-position '(1 2) (range from: 0)))
(print (subsequence-position \"ab\" (range from: 0)))
(print (subsequence-position #(1 2) (range from: 0)))
(print (subsequence-position '() (range from: 0)))
(print (subsequence-position (range from: 0) '(5 6 7)))
(print (subsequence-position \"hello world\" \"o\" count: 2))
(print (subsequence-position \"hello\" \"hellox\"))
(print (subsequence-position \"hello\" \"\" count: 6))
(print (subsequence-position \"hello\" \"\" count: 7))"
  "#f
#f
#f
#f
5
7
#f
5
#f
")
 ;; An array keeps a list of its own dimensions: changing the caller's,
 ;; or what dimensions answers, changes nothing.
 (array-dimensions-not-shared
  "(define dims (list 2 3))
(define a (make <array> dimensions: dims fill: 0))
(set! (aref a 1 2) 'last)
(set! (first dims) 3) (set! (second dims) 2)
(print (dimensions a))
(print (handler-case (aref a 2 1) ((<error> condition: c) (format #f \"~a\" c))))
(set! (first (dimensions a)) 99)
(print (dimensions a))
(print (aref a 1 2))"
  "(2 3)
\"aref: the index 2 is out of bounds\"
(2 3)
last
")
 ;; Chapter 12: add's result shares no structure with the list; add-new
 ;; answers the list itself when the element is there.
 (add-to-list-copies
  "(define l (list 3 4 5))
(define r (add l 1))
(print r)
(print (id? (cdr r) l))
(print (id? (cdr (add-new l 9)) l))
(print (id? (add-new l 4) l))
(print (add '() 1))
(print (add (cons 1 2) 0))
(set! (second r) 'x)
(print l)"
  "(1 3 4 5)
#f
#f
#t
(1)
(0 1 . 2)
(3 4 5)
")
 ;; append takes any number of lists, in a loop.
 (append-many-lists
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define ls (map list (as <list> (range from: 0 up-to: 200000))))
(print (size (apply append ls)))
(print (append '()))
(define t3 (list 9))
(define a (append '(1) '() '(2 3) t3))
(print a)
(print (id? (cdddr a) t3))
(print (append '(1) 5))
(print (try (method () (append '(1) 5 '(2)))))
(define src (list 1 2))
(define b (append src '(3)))
(set! (first b) 'x)
(print src)"
  "200000
()
(1 2 3 9)
#t
(1 . 5)
\"ERR: 5 is not an instance of {the class <list>}\"
(1 2)
")
 ;; An unbounded range converts to no other collection.
 (as-from-unbounded-range
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define r (range from: 0))
(for-each ((c (list <vector> <simple-object-vector> <stretchy-vector> <array> <list> <pair>
                    <string> <byte-string> <unicode-string> <deque> <table>)))
          ()
  (print (try (method () (as c r)))))
(print (list (id? (as <range> r) r) (id? (as <collection> r) r) (id? (as <sequence> r) r)))
(print (as <vector> (range from: 1 up-to: 4)))
(print (size (as <table> (range from: 1 up-to: 4))))"
  "\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
(#t #t #t)
#(1 2 3)
3
")
 ;; No target holds the elements of an unbounded insert sequence.
 (replace-subsequence-unbounded-insert
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define v (vector 1 2 3))
(print (try (method () (replace-subsequence! v (range from: 0)))))
(print (try (method () (replace-subsequence! (make <stretchy-vector>) (range from: 5)))))
(print v)
(print (replace-subsequence! v (range from: 7 size: 2) start: 1))"
  "\"ERR: replace-subsequence!: the sequence is too short\"
\"ERR: replace-subsequence!: the sequence is too short\"
#(1 2 3)
#(1 7 8)
")
 ;; The comparisons take their arguments pair by pair, in linear time
 ;; however many there are.
 (comparisons-of-many-arguments
  "(define ones (bind ((l '())) (dotimes (i 40000) (set! l (cons 1 l))) l))
(define up (bind ((l '())) (dotimes (i 40000) (set! l (cons (- 40000 i) l))) l))
(print (list (apply = ones) (apply < up) (apply <= ones) (apply > (reverse up))
             (apply >= ones) (apply < ones) (apply > ones)))
(print (list (= 1 1 2) (= 1 1 1) (< 1 2 3 3) (<= 1 2 3 3) (> 3 2 1) (>= 3 3 4) (>= 3 3 2)))"
  "(#t #t #t #t #t #f #f)
(#f #t #f #t #t #f #t)
")
 ;; An unbounded range is refused as a collection of another class, which
 ;; would have no end; as a class that is not a collection, it cannot be
 ;; converted, bounded or not.
 (as-unbounded-range-non-collection
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <my> (<object>))
(print (try (method () (as <integer> (range from: 0)))))
(print (try (method () (as <my> (range from: 0)))))
(print (try (method () (as <integer> (range from: 0 up-to: 2)))))
(print (try (method () (as <table> (range from: 0)))))
(print (try (method () (as <deque> (range from: 0)))))"
  "\"ERR: as: {range 0 by 1} cannot be converted to {the class <integer>}\"
\"ERR: as: {range 0 by 1} cannot be converted to {the class <my>}\"
\"ERR: as: {range 0 by 1 size 2} cannot be converted to {the class <integer>}\"
\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
")
 ;; A table compares a stored key with the key given, the stored key
 ;; first, as chapter 12's element does (= (current-key c state) key).
 (table-key-comparison-order
  "(define *calls* '())
(define-class <key> (<object>) (name init-keyword: name:))
(define-method binary= ((a <key>) (b <key>))
  (set! *calls* (cons (list (name a) (name b)) *calls*))
  (id? (name a) (name b)))
(define-method =hash ((a <key>)) 0)
(define tb (make <table>))
(set! (element tb (make <key> name: 'stored)) 1)
(element tb (make <key> name: 'probe) default: #f)
(print *calls*)
(set! *calls* '())
(remove-key! tb (make <key> name: 'probe))
(print *calls*)
(set! *calls* '())
(set! (element tb (make <key> name: 'probe)) 2)
(print *calls*)"
  "((stored probe))
((stored probe))
((stored probe))
")
 ;; A table's elements as as and shallow-copy see them are those its
 ;; iteration gives; map-as aligns it by its keys, through element.
 (table-subclass-own-element
  "(define-class <ttb> (<table>))
(define-method element ((tb <ttb>) key #key default) (list 'el key))
(define tb (make <ttb>))
(set! (element tb 'a) 1)
(define-method elements (c) (bind ((r '())) (do (method (x) (set! r (cons x r))) c) r))
(print (elements tb))
(print (as <list> tb))
(print (as <vector> tb))
(print (elements (shallow-copy tb)))
(print (map-as <list> identity tb))"
  "(1)
(1)
#(1)
(1)
((el a))
")
 ;; =hash must answer an integer (chapter 9).
 (hash-not-an-integer
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <fh> (<object>)) (define-method =hash ((a <fh>)) 1.5)
(define-class <sh> (<object>)) (define-method =hash ((a <sh>)) 'sym)
(define-class <rh> (<object>)) (define-method =hash ((a <rh>)) 7/2)
(print (try (method () (set! (element (make <table>) (make <fh>)) 'a))))
(print (try (method () (set! (element (make <table>) (make <sh>)) 'a))))
(print (try (method () (element (make <table>) (make <rh>) default: 0))))"
  "\"ERR: =hash: the hash code is not an integer: 1.5\"
\"ERR: =hash: the hash code is not an integer: sym\"
\"ERR: =hash: the hash code is not an integer: 7/2\"
")
 ;; expt with the power -2^62, when the result fits (Bugs05 C20).
 (expt-least-power
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (expt 1 -4611686018427387904))))
(print (try (method () (expt -1 -4611686018427387904))))
(print (try (method () (expt 0 -4611686018427387904))))
(print (try (method () (expt 2/3 -2))))
(print (try (method () (expt 2 -1))))"
  "1
1
\"ERR: division by zero\"
9/4
1/2
")
 ;; Range arithmetic overflows only when a value is beyond 63 bits
 ;; (Bugs05 C18).
 (range-arithmetic-fits
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define r (range from: -4611686018427387903 by: 2 up-to: 3))
(print (try (method () (element r (- (size r) 1)))))
(print (try (method () (last r))))
(print (try (method () (as <list> (copy-sequence (range from: 4611686018427387900 through: 4611686018427387903) start: 4)))))
(print (try (method () (first (reverse (range from: 9007199254740992 by: -7 up-to: -4611686018427387904))))))
(print (try (method () (as <list> (intersection (range from: 0 by: 3000000000 size: 4) (range from: 0 by: 3000000001 size: 4))))))"
  "1
1
()
-4611686018427387903
(0)
")
 ;; A range's size is counted exactly, though its bound less its start,
 ;; or their quotient by the step, is beyond 63 bits; it is clamped at 0
 ;; and at size: first, and a difference of rationals by a float step is
 ;; rounded once (chapter 12; Bugs10 C4).
 (range-count-of-wide-bounds
  "(print (range from: 1/2 up-to: 3000000000000000000))
(print (range from: 0.0 up-to: 1e19 size: 3))
(print (range from: 1e19 up-to: 0))
(print (range from: 1/2 by: 1/1000000000000 through: 10000000 size: 2))
(print (size (range from: 5/2 by: -1 up-to: 3000000000000000000)))
(print (range from: -4611686018427387904 up-to: 4611686018427387903 size: 3))
(print (range from: -4611686018427387904 through: 4611686018427387903 size: 3))
(print (range from: 4611686018427387903/2 through: -4611686018427387903/3 by: -1/5 size: 5))
(print (size (range from: 0.5 through: -1e30 by: 0.5)))
(print (size (range from: 1/2 through: 4611686018427387903/2 by: 1/4611686018427387903 size: 9)))
(print (size (range from: -4611686018427387903/3 up-to: 4611686018427387903 by: 1024.0)))
(print (size (range from: -4611686018427387903/3 through: 4611686018427387903 by: 1024.0)))
(print (size (range from: 570208001626381/992813 up-to: -632927399868971582 by: 41.04822198495553 size: 5)))"
  "{range 1/2 by 1 size 3000000000000000000}
{range 0.0 by 1 size 3}
{range 1.0e19 by 1 size 0}
{range 1/2 by 1/1000000000000 size 2}
0
{range -4611686018427387904 by 1 size 3}
{range -4611686018427387904 by 1 size 3}
{range 4611686018427387903/2 by -1/5 size 5}
0
9
6004799503160661
6004799503160662
0
")
 ;; A range whose step is zero meets another as test: says: = finds 1
 ;; and 1.0 the same, and the elements kept are the first range's
 ;; (Bugs07 B7)
 (range-intersection-zero-step-test
  "(print (intersection (list 1 1) (range from: 1.0 size: 3) test: =))
(print (intersection (range from: 1 by: 0 size: 2) (range from: 1.0 size: 3) test: =))
(print (intersection (range from: 1.0 size: 3) (range from: 1 by: 0 size: 2) test: =))
(print (intersection (range from: 1.0 size: 3) (range from: 1 by: 0 size: 2)))
(print (intersection (range from: 1 size: 3) (range from: 2 by: 0 size: 2)))
(print (intersection (range from: 1/2 by: 1/2) (range from: 3.0 by: 0 size: 2) test: =))
(print (intersection (range from: 0.5 by: 0.25) (range from: 3 by: 0 size: 2) test: =))"
  "(1 1)
{range 1 by 0 size 2}
{range 1.0 by 1 size 1}
{range 0 by 1 size 0}
{range 2 by 1 size 1}
{range 3 by 1 size 1}
{range 3.0 by 1 size 1}
")
 ;; The intersection of two ranges finds their common point at once,
 ;; however long the steps' period (Bugs05 C24); last of a range.
 (range-intersection-common-point
  "(define-method show (r) (print (if (size r) (list r (as <list> r)) r)))
(show (intersection (range from: 1 by: 1000000007 size: 3) (range from: 0 by: 998244353 size: 3)))
(show (intersection (range from: 1 by: 1000000007) (range from: 0 by: 998244353 size: 3)))
(show (intersection (range from: 18 by: -2) (range from: 0 by: 3 size: 10)))
(show (intersection (range from: 5 by: 6) (range from: 1 by: 4)))
(show (intersection (range from: 5 by: -6) (range from: 1 by: -4)))
(show (intersection (range from: 1/2 by: 1/3 size: 20) (range from: 0 by: 1/4 size: 30)))
(show (intersection (range from: 1/2 by: -1/3) (range from: 7 by: -1/4)))
(show (intersection (range from: -7 by: 3 size: 20) (range from: 50 by: -5 size: 30)))
(show (intersection (range from: 0 by: 999999937 size: 3) (range from: 999999937 by: 999999929)))
(print (last (range from: 0 size: 300000000)))
(print (last (range from: 0 size: 0) default: 'none))
(print (last (range from: 3 by: -2 size: 4)))"
  "({range 0 by 1 size 0} ())
({range 0 by 1 size 0} ())
({range 18 by -6 size 4} (18 12 6 0))
{range 5 by 12}
{range -7 by -12}
({range 1/2 by 1 size 7} (1/2 3/2 5/2 7/2 9/2 11/2 13/2))
{range 1/2 by -1}
({range 5 by 15 size 4} (5 20 35 50))
({range 999999937 by 999999866000004473 size 1} (999999937))
299999999
none
-3
")
 ;; An instance of a program's subclass of <character> is a table key
 ;; as any object (Bugs05 C21).
 (character-subclass-hash
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <mychar> (<character>))
(define c (make <mychar>))
(define d (make <mychar>))
(print (try (method () (bind ((tb (make <table>))) (set! (element tb c) 1) (set! (element tb d) 2) (set! (element tb #\\a) 3) (list (element tb c) (element tb d) (element tb #\\a) (size tb))))))
(print (try (method () (list (= c c) (= c d) (= c #\\a)))))"
  "(1 2 3 3)
(#t #f #f)
")
 ;; <complex> is instantiable (chapter 14): its init-keywords give the
 ;; parts to make-rectangular or make-polar, no other combination being
 ;; legal (Bugs05 L14).
 (make-complex-keywords
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (make <complex>))))
(print (try (method () (make <complex> real: 5))))
(print (try (method () (make <complex> real: 2.5 imag: 0))))
(print (try (method () (make <complex> magnitude: 3 angle: 0))))
(print (try (method () (make <complex> real: 1 angle: 0))))
(print (try (method () (make <complex> foo: 1))))"
  "0
5
2.5
3
\"ERR: make: an invalid combination of init-keywords for <complex>\"
\"ERR: keyword argument not accepted: foo:\"
")
 ;; A program's subclass of <vector>, <array> or <sequence> with no
 ;; iteration protocol of its own: using it as a collection is the error
 ;; that no initial-state method applies, not an empty vector, and an
 ;; error that names it does not iterate it (Bugs05 L15).
 (storage-less-collection-subclass
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <my> (<vector>))
(define-class <ma> (<array>))
(define-class <ms> (<sequence>))
(do (method (x)
      (print (list (try (method () (size x)))
                   (try (method () (empty? x)))
                   (try (method () (element x 0)))
                   (try (method () (as <list> x))))))
    (list (make <my>) (make <ma>) (make <ms>)))
(print (try (method () (dimensions (make <ma>)))))
(print (try (method () (format #f \"~a\" (make <ma>)))))
(print (try (method () (format #f \"~a\" (make <my>)))))"
  "(\"ERR: no applicable method for initial-state\" \"ERR: no applicable method for initial-state\" \"ERR: no applicable method for initial-state\" \"ERR: no applicable method for initial-state\")
(\"ERR: no applicable method for initial-state\" \"ERR: no applicable method for initial-state\" \"ERR: no applicable method for initial-state\" \"ERR: no applicable method for initial-state\")
(\"ERR: no applicable method for initial-state\" \"ERR: no applicable method for initial-state\" \"ERR: no applicable method for initial-state\" \"ERR: no applicable method for initial-state\")
\"ERR: no applicable method for initial-state\"
\"{instance of <ma>}\"
\"ERR: no applicable method for initial-state\"
")
 ;; With the iteration protocol, such a subclass of <vector> is enough:
 ;; element, aref, dimensions and add work through it (chapter 12,
 ;; "Defining a New Collection Class"; Bugs07 L3).
 (vector-subclass-by-protocol
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <v3> (<vector>))
(define-method initial-state ((v <v3>)) 0)
(define-method next-state ((v <v3>) i) (if (< i 2) (+ i 1) #f))
(define-method current-element ((v <v3>) i) (* 10 i))
(define-method size ((v <v3>)) 3)
(define-method class-for-copy ((v <v3>)) <simple-object-vector>)
(define v (make <v3>))
(print (as <list> v))
(print (try (method () (element v 1))))
(print (try (method () (aref v 1))))
(print (try (method () (dimensions v))))
(print (try (method () (add v 5))))
(print (try (method () (element v 7 default: 'none))))
(print (try (method () (element v 7))))"
  "(0 10 20)
10
10
(3)
#(5 0 10 20)
none
\"ERR: element: there is no element at the index 7\"
")
 ;; Chapter 11: shallow-copy makes the copy by calling make on the
 ;; class-for-copy -- a range's copy is a list, and an instance whose
 ;; class-for-copy is another class is copied into one, with the values
 ;; of the slots the two share (Bugs05 B4).
 (shallow-copy-uses-class-for-copy
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <a> (<object>) (s init-value: 1) (t))
(define-class <b> (<a>) (u init-value: 3))
(define-class <w> (<a>) (v init-value: 4))
(define-method class-for-copy ((x <w>)) <b>)
(define w (make <w>))
(set! (s w) 10)
(define c (shallow-copy w))
(print (list (object-class c) (s c) (slot-initialized? c t) (u c)))
(define r (shallow-copy (range from: 1 up-to: 4)))
(print (list r (object-class r)))
(print (try (method () (shallow-copy (range from: 0)))))
(define a (make <a>))
(set! (t a) 5)
(define a2 (shallow-copy a))
(print (list (object-class a2) (s a2) (t a2) (id? a a2)))
(print (map object-class (map shallow-copy (list '(1) (vector 1) \"x\" (as <deque> '(1))))))"
  "({the class <b>} 10 #f 3)
((1 2 3) {the class <pair>})
\"ERR: as: the range is unbounded\"
({the class <a>} 1 5 #f)
({the class <pair>} {the class <simple-object-vector>} {the class <byte-string>} {the class <deque>})
")
 ;; Chapter 12: member? answers a true value -- #t for every collection
 ;; but a list, whose is the tail -- whatever true value the test
 ;; answers (Bugs05 B8).
 (member-true-value
  "(define-method tst (a b) (and (= a b) 'yes))
(define tb (make <table>))
(set! (element tb 'k) 2)
(define a (make <array> dimensions: '(1 2) fill: 2))
(print (map (method (c) (member? 2 c test: tst))
            (list #(1 2 3) (range from: 0 up-to: 5) \"a\" (as <deque> '(1 2)) (as <stretchy-vector> '(2)) tb a '(1 2 3))))
(print (map (method (c) (member? 9 c test: tst))
            (list #(1 2 3) (range from: 0 up-to: 5) (as <deque> '(1 2)) tb a '(1 2 3))))"
  "(#t #t #f #t #t #t #t (2 3))
(#f #f #f #f #f #f)
")
 ;; Chapter 15: a symbol keeps the case it was first entered in.  The
 ;; library's own local names are not entered before the program -- as
 ;; may spell one first -- and an unbound variable's name is spelled as
 ;; its symbol is (Bugs05 B9).
 (symbol-spelling-library-local-names
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (as <symbol> \"LATER\"))
(print 'later)
(print 'Later)
(print (as <symbol> \"THROUGH\"))
(print (as <symbol> \"Each-Subclass\"))
(define-class <a> (<object>) (s) (t allocation: each-subclass))
(print (map slot-allocation (slot-descriptors <a>)))
(print (as <symbol> \"Print\"))
(print (as <symbol> \"UNDEF\"))
(print (try (method () undef)))"
  "LATER
LATER
LATER
THROUGH
Each-Subclass
#(instance Each-Subclass)
print
UNDEF
\"ERR: the variable UNDEF@dylan-user has no value\"
")
 ;; A program's own subclass of <number> is none of the library's
 ;; numbers: the library's methods on them do not apply, and its
 ;; instances are = by id? (Bugs05 B10).
 (program-number-subclass
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <v2> (<number>))
(define p (make <v2>))
(define q (make <v2>))
(do (method (f) (print (try f)))
    (list (method () (as <float> p))
          (method () (as <integer> p))
          (method () (as <complex> p))
          (method () (as <number> p))
          (method () (integral? p))
          (method () (zero? p))
          (method () (abs p))
          (method () (sqrt p))
          (method () (sin p))
          (method () (expt p 2))
          (method () (max p 1))
          (method () (< 1 p))
          (method () (+ 1 p))
          (method () (floor p))
          (method () (bind ((tb (make <table>))) (set! (element tb p) 1) (element tb p)))
          (method () (rationalize p))
          (method () (angle p))
          (method () (magnitude p))
          (method () (imag-part p))
          (method () (real-part p))
          (method () (numerator p))))
(print (list (= p p) (= p q) (= p 1) (member? p (list 1 p) test: =)))"
  "\"ERR: as: {instance of <v2>} cannot be converted to {the class <float>}\"
\"ERR: as: {instance of <v2>} cannot be converted to {the class <integer>}\"
\"ERR: as: {instance of <v2>} cannot be converted to {the class <complex>}\"
{instance of <v2>}
\"ERR: no applicable method for integral?\"
\"ERR: not a number: {instance of <v2>}\"
\"ERR: no applicable method for abs\"
\"ERR: no applicable method for sqrt\"
\"ERR: no applicable method for sin\"
\"ERR: no applicable method for expt\"
\"ERR: no applicable method for binary<\"
\"ERR: no applicable method for binary<\"
\"ERR: not a number: {instance of <v2>}\"
\"ERR: no applicable method for floor\"
\"ERR: not a number: {instance of <v2>}\"
\"ERR: no applicable method for rationalize\"
\"ERR: no applicable method for angle\"
\"ERR: no applicable method for magnitude\"
\"ERR: no applicable method for imag-part\"
\"ERR: no applicable method for real-part\"
\"ERR: no applicable method for numerator\"
(#t #f #f ({instance of <v2>}))
")
 ;; as answers an object already of the class, and else makes an
 ;; instance; concatenate-as always makes one -- so neither converts to
 ;; an abstract collection class the object is not already of
 ;; (Bugs05 B11).
 (as-abstract-collection-class
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (as <explicit-key-collection> (list 1 2)))))
(print (try (method () (as <explicit-key-collection> (vector 1 2)))))
(print (try (method () (as <mutable-sequence> (list 1 2)))))
(print (try (method () (concatenate-as <mutable-sequence> '(1) '(2)))))
(print (try (method () (concatenate-as <list> '(1) #(2)))))
(print (try (method () (concatenate-as <vector> '(1) '(2)))))
(print (try (method () (concatenate-as <byte-string> \"a\" '(#\\b)))))
(print (try (method () (concatenate-as <deque> '(1) '(2)))))"
  "\"ERR: as: (1 2) cannot be converted to {the class <explicit-key-collection>}\"
#(1 2)
(1 2)
\"ERR: cannot make an instance of this class: {the class <mutable-sequence>}\"
(1 2)
#(1 2)
\"ab\"
{<deque> 1 2}
")
 ;; subsequence-position and sort call a test on the same pairs, in the
 ;; same order, in both implementations: an inconsistent test orders
 ;; elements alike (Bugs05 B12).
 (sequence-test-call-order
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define calls '())
(define-method logged (a b) (set! calls (cons (list a b) calls)) (= a b))
(print (try (method () (subsequence-position '(z z) \"hello\" test: >))))
(print (subsequence-position '(1 2 3 1 2 3) '(2 3) test: logged count: 2))
(print (reverse calls))
(print (list (subsequence-position \"abc\" \"\") (subsequence-position \"abc\" \"\" count: 4)
             (subsequence-position \"abc\" \"\" count: 5) (subsequence-position \"hello\" \"lo\")))
(define keys '(5 3 5 1 3 2 5 4 1 2 3))
(print (sort (map (method (k i) (list k i)) keys (range from: 0 size: 11))
             test: (method (a b) (= (first a) (first b)))))
(set! calls '())
(print (sort '(3 1 2 5 4) test: (method (a b) (set! calls (cons (list a b) calls)) (< a b))))
(print (reverse calls))
(define d (as <deque> '(3 1 2)))
(sort! d)
(define sv (as <stretchy-vector> '(3 1 2)))
(sort! sv test: >)
(print (list d sv))"
  "#f
4
((1 2) (2 2) (3 3) (3 2) (1 2) (2 2) (3 3))
(0 3 #f 3)
((5 2) (5 0) (3 4) (3 1) (1 8) (1 3) (2 9) (2 5) (5 6) (4 7) (3 10))
(1 2 3 4 5)
((1 3) (5 2) (2 1) (2 3) (5 3) (4 1) (4 2) (4 3) (4 5))
({<deque> 1 2 3} {<stretchy-vector> 3 2 1})
")
 ;; An array's iteration state, a vector's included, is the row-major
 ;; index of its element in both implementations; a general array's key
 ;; is a vector of its subscripts (Bugs05 B12).
 (array-iteration-states
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define a (make <array> dimensions: '(2 3) fill: 0))
(define a0 (make <array> dimensions: '() fill: 7))
(define sv (as <stretchy-vector> '(1 2)))
(do (method (c)
      (print (try (method () (bind ((s (initial-state c)))
                               (list s (next-state c s) (final-state c)
                                     (previous-state c (final-state c))))))))
    (list (vector 1 2 3) \"abc\" sv a (make <vector> size: 0)))
(do (method (c)
      (print (list (try (method () (current-element c 5)))
                   (try (method () (current-element c -1)))
                   (try (method () (next-state c -3)))
                   (try (method () (previous-state c 0)))
                   (try (method () (current-key c 4))))))
    (list (vector 1 2) \"ab\" sv a a0))
(set! (current-element a 5) 'x)
(print (list (element a (vector 1 2)) (key-sequence a)))
(print (bind ((s (initial-state a0))) (list s (current-element a0 s) (next-state a0 s) (current-key a0 s))))"
  "(0 1 2 1)
(0 1 2 1)
(0 1 1 0)
(0 1 5 4)
\"ERR: no applicable method for next-state\"
(\"ERR: element: the index is out of range: 5\" \"ERR: element: the index is out of range: -1\" -2 #f 4)
(\"ERR: element: the index is out of range: 5\" \"ERR: element: the index is out of range: -1\" -2 #f 4)
(\"ERR: element: there is no element at the index 5\" \"ERR: element: there is no element at the index -1\" -2 #f 4)
(0 \"ERR: element: the index is out of range: -1\" -2 #f #(1 1))
(\"ERR: element: the index is out of range: 5\" \"ERR: element: the index is out of range: -1\" -2 #f #())
(x (#(0 0) #(0 1) #(0 2) #(1 0) #(1 1) #(1 2)))
(0 7 #f #())
")
 ;; Dividing by zero with floor/ and its family is a division by zero,
 ;; a float or not (Bugs05 B15).
 (division-family-zero-by-zero
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"~a\" c))))
(for-each ((f (list floor/ ceiling/ round/ truncate/ modulo remainder)))
  ()
  (print (list (try (method () (f 0.0 0))) (try (method () (f 0 0.0)))
               (try (method () (f 1.5 0))) (try (method () (f 0 0))))))"
  "(\"division by zero\" \"division by zero\" \"division by zero\" \"division by zero\")
(\"division by zero\" \"division by zero\" \"division by zero\" \"division by zero\")
(\"division by zero\" \"division by zero\" \"division by zero\" \"division by zero\")
(\"division by zero\" \"division by zero\" \"division by zero\" \"division by zero\")
(\"division by zero\" \"division by zero\" \"division by zero\" \"division by zero\")
(\"division by zero\" \"division by zero\" \"division by zero\" \"division by zero\")
")
 ;; An improper list's tail is a <type-error> in sort as elsewhere;
 ;; reduce calls its function before it finds the next state, as each
 ;; iteration does; a key that denotes no index, or a negative one, has no
 ;; element, with no walk of the sequence (Bugs05 B16).
 (improper-list-errors
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"~a\" c))))
(print (try (method () (sort (cons 2 (cons 1 3))))))
(print (try (method () (sort! (cons 2 (cons 1 3))))))
(print (try (method () (reduce + 0 (cons 'a 'g)))))
(print (try (method () (reduce1 (method (v a) (print a)) (cons 1 (cons 2 'g))))))
(print (try (method () (element (cons 1 'g) 'g))))
(print (try (method () (element (cons 1 'g) 1.5 default: 5))))
(print (try (method () (element (cons 1 (cons 2 'g)) 1.0))))
(print (try (method () (set! (element (cons 1 'g) 'g) 2))))
(print (try (method () (set! (element (cons 1 'g) -1) 2))))
(define-class <s> (<mutable-sequence>) (v init-function: (method () (vector 0 10 20))))
(define-method initial-state ((s <s>)) (print 'init) 0)
(define-method next-state ((s <s>) st) (if (< st 2) (+ st 1) #f))
(define-method current-element ((s <s>) st) (element (v s) st))
(define-method (setter current-element) ((s <s>) st x) (set! (element (v s) st) x))
(print (try (method () (element (make <s>) 1.0))))
(print (try (method () (element (make <s>) 'g))))
(print (try (method () (set! (element (make <s>) -1) 3))))
(bind ((s (make <s>))) (set! (element s 2.0) 7) (print (v s)))"
  "\"3 is not an instance of {the class <list>}\"
\"3 is not an instance of {the class <list>}\"
\"no applicable method for binary+\"
2
\"g is not an instance of {the class <list>}\"
\"element: there is no element at the index g\"
5
2
\"element: there is no element at the index g\"
\"element: there is no element at the index -1\"
init
10
\"element: there is no element at the index g\"
\"element: there is no element at the index -1\"
init
#(0 10 7)
")
 ;; add! and reverse! on an unbounded range name themselves in their
 ;; errors, and member?'s and (setter aref)'s errors are worded alike
 ;; (Bugs05 B17).
 (unbounded-range-errors-named
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"~a\" c))))
(define u (method () (range from: 0)))
(print (try (method () (add (u) 1))))
(print (try (method () (add! (u) 1))))
(print (try (method () (add-new (u) -1))))
(print (try (method () (add-new! (u) -1))))
(print (try (method () (sort (u)))))
(print (try (method () (sort! (u)))))
(print (try (method () (reverse (u)))))
(print (try (method () (reverse! (u)))))
(print (try (method () (member? 3 (u) test: (method (a b) (= a b))))))
(print (try (method () ((setter aref) (make <array> dimensions: '(2 2))))))
(print (add! (range from: 0 size: 2) 5))
(print (reverse! (range from: 0 size: 3)))"
  "\"add: the range is unbounded\"
\"add!: the range is unbounded\"
\"add: the range is unbounded\"
\"add: the range is unbounded\"
\"as: the range is unbounded\"
\"as: the range is unbounded\"
\"reverse: the range is unbounded\"
\"reverse!: the range is unbounded\"
\"member?: a test: on an unbounded range might not terminate\"
\"(setter aref): no new value given\"
(5 0 1)
{range 2 by -1 size 3}
")
 ;; The library walks its own lists itself, not by the generic functions,
 ;; whose methods a program may add: aligning a table's keys, removing a
 ;; key, curry, printing a character, arrays and as <range> (Bugs07 C9).
 (library-lists-not-generic
  "(define-method choose ((f <function>) (l <pair>)) '())
(define-method append ((l <list>) #rest more) '(appended))
(define-method find-pair (item (l <list>) #key test) #f)
(define-method every? ((f <function>) (l <list>) #rest more) #f)
(define-method reduce ((f <function>) init (l <list>)) 0)
(define-method copy-sequence ((l <list>) #key start end) '())
(define-method last ((l <list>) #key default) 'last)
(define t (make <table>))
(set! (element t 'a) 1)
(set! (element t 'b) 2)
(define m (map + t t))
(print (list (size m) (element m (quote a)) (element m (quote b))))
(remove-key! t 'a)
(print t)
(print ((curry list 1) 2))
(print ((rcurry list 1) 2))
(print #\\space)
(print #\\newline)
(define a (make <array> dimensions: '(2 3) fill: 0))
(print (size a))
(set! (aref a 1 2) 'x)
(print (aref a 1 2))
(print (element a '(1 2)))
(set! (element a '(0 1)) 'y)
(print (aref a 0 1))
(print (as <range> '(1 2 3)))
(print (intersection '(1 2 3) '(2 3 4)))"
  "(2 2 4)
{table b => 2}
(1 2)
(2 1)
#\\space
#\\newline
6
x
x
y
{range 1 by 1 size 3}
(2 3)
")
 ;; modulo is floor/'s remainder, remainder truncate/'s, and lcm divides,
 ;; by the library's own arithmetic, not a program's floor/ or truncate/
 ;; (Bugs07 B6).
 (library-division-not-generic
  "(define-method floor/ ((a <integer>) (b <integer>)) (values 'fq 'fr))
(define-method truncate/ ((a <integer>) (b <integer>)) (values 'tq 'tr))
(print (list (modulo 7 2) (modulo -7 2) (remainder -7 2) (lcm 4 6) (lcm 4 -6)))
(print (list (modulo 7.5 2) (remainder -7.5 2)))"
  "(1 1 -1 12 12)
(1.5 -1.5)
")
 ;; reverse! of a range reverses it by the library's own reverse, not a
 ;; program's (Bugs07 B19).
 (range-reverse!-not-generic
  "(define-method reverse ((r <range>)) (next-method))
(define r (range from: 3 by: -1 size: 3))
(reverse! r)
(print r)
(define-method reverse ((r <range>)) '(1 2))
(define s (range from: 0 by: 2 size: 4))
(print (reverse! s))
(print (reverse! (range from: 5 size: 0)))"
  "{range 1 by 1 size 3}
{range 6 by -2 size 4}
{range 5 by 1 size 0}
")
 ;; An instance of a program's subclass of <range> is bounded if its size
 ;; method says so, and is walked by its iteration protocol (chapter 12,
 ;; "Defining a New Collection Class"; Bugs07 B8).
 (range-subclass-by-protocol
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <r2> (<range>))
(define-method size ((r <r2>)) 3)
(define-method initial-state ((r <r2>)) 0)
(define-method next-state ((r <r2>) s) (if (< s 2) (+ s 1) #f))
(define-method current-element ((r <r2>) s) (* s 10))
(define x (make <r2>))
(print (try (method () (as <list> x))))
(print (try (method () (add-new x 5))))
(print (try (method () (id? (add-new x 10) x))))
(print (try (method () (sort x test: >))))
(print (try (method () (apply list x))))
(print (try (method () (last x))))
(print (try (method () (add x 5))))
(print (try (method () (concatenate x '(1)))))"
  "(0 10 20)
(5 0 10 20)
#t
(20 10 0)
(0 10 20)
20
(5 0 10 20)
(0 10 20 1)
")
 ;; A function that would make a sequence of all of an unbounded range's
 ;; elements says so, naming itself, as as and concatenate do; walked in
 ;; step with a bounded sequence, the range is not refused (Bugs07 B9).
 (unbounded-range-whole-sequence
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (map identity (range)))))
(print (try (method () (map + (range) (range)))))
(print (try (method () (map-as <vector> identity (range)))))
(print (try (method () (choose even? (range)))))
(print (try (method () (choose-by even? (range) (range)))))
(print (try (method () (remove (range) 1))))
(print (try (method () (remove! (range) 1))))
(print (try (method () (union '(1) (range)))))
(print (try (method () (union (range) '(1)))))
(print (try (method () (remove-duplicates (range)))))
(print (try (method () (remove-duplicates! (range)))))
(print (try (method () (intersection (range) '(1 2)))))
(print (map + (range) '(1 2)))
(print (choose-by even? (range) '(a b c)))
(print (intersection '(1 2 x) (range)))"
  "\"ERR: map: the range is unbounded\"
\"ERR: map: the range is unbounded\"
\"ERR: map-as: the range is unbounded\"
\"ERR: choose: the range is unbounded\"
\"ERR: choose-by: the range is unbounded\"
\"ERR: remove: the range is unbounded\"
\"ERR: remove!: the range is unbounded\"
\"ERR: union: the range is unbounded\"
\"ERR: union: the range is unbounded\"
\"ERR: remove-duplicates: the range is unbounded\"
\"ERR: remove-duplicates!: the range is unbounded\"
\"ERR: intersection: the range is unbounded\"
(1 3)
(a c)
(1 2)
")
 ;; So does one given a circular list, whose size is #f, apply too; a walk
 ;; in step with a proper list, or to an end:, ends (Bugs07 B10).
 (circular-list-whole-sequence
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define c (bind ((x (list 1 2))) (set! (cdr (cdr x)) x) x))
(print (size c))
(print (try (method () (apply list c))))
(print (try (method () (as <vector> c))))
(print (try (method () (copy-sequence c))))
(print (try (method () (as <stretchy-vector> c))))
(print (try (method () (as <deque> c))))
(print (try (method () (as <string> c))))
(print (try (method () (add c 0))))
(print (try (method () (reverse c))))
(print (try (method () (concatenate c '(1)))))
(print (try (method () (concatenate '(1) c))))
(print (try (method () (sort c))))
(print (try (method () (sort! c))))
(print (try (method () (map identity c))))
(print (try (method () (choose odd? c))))
(print (try (method () (remove c 1))))
(print (copy-sequence c end: 5))
(print (map + c '(10 20 30)))"
  "#f
\"ERR: apply: the list is circular\"
\"ERR: as: the list is circular\"
\"ERR: copy-sequence: the list is circular\"
\"ERR: as: the list is circular\"
\"ERR: as: the list is circular\"
\"ERR: as: the list is circular\"
\"ERR: add: the list is circular\"
\"ERR: reverse: the list is circular\"
\"ERR: concatenate: the list is circular\"
\"ERR: concatenate: the list is circular\"
\"ERR: sort: the list is circular\"
\"ERR: sort!: the list is circular\"
\"ERR: map: the list is circular\"
\"ERR: choose: the list is circular\"
\"ERR: remove: the list is circular\"
(1 2 1 2 1)
(11 22 31)
")
 ;; But as of a list to a class it is already an instance of is the list
 ;; itself (chapter 11), though it be circular (Bugs08 L9)
 (as-of-a-circular-list-to-its-own-class
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define c (bind ((x (list 1 2))) (set! (cdr (cdr x)) x) x))
(print (list (try (method () (id? (as <list> c) c))) (try (method () (id? (as <pair> c) c))) (try (method () (id? (as <sequence> c) c)))))
(print (try (method () (as <list> (as <deque> '(1 2))))))
(print (try (method () (as <pair> (make <vector> size: 0)))))
(print (try (method () (as <pair> (range from: 1)))))
(print (try (method () (as <list> (range from: 1)))))"
  "(#t #t #t)
(1 2)
\"ERR: as: #() cannot be converted to {the class <pair>}\"
\"ERR: as: the range is unbounded\"
\"ERR: as: the range is unbounded\"
")
 ;; replace-subsequence! walks only the states it writes, and the one
 ;; after: one that finishes before a dotted list's tail answers (Bugs08
 ;; L8)
 (replace-subsequence-of-a-dotted-list
  "(define-method t1 (f) (handler-case (f) ((<type-error> condition: c) \"type-error\") ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (t1 (method () (replace-subsequence! (list* 1 2 3) '(z)))))
(print (t1 (method () (replace-subsequence! (list* 1 2 3) '()))))
(print (t1 (method () (replace-subsequence! (list* 1 2 3) #(4)))))
(print (t1 (method () (replace-subsequence! (list* 1 2 3) \"x\"))))
(print (t1 (method () (replace-subsequence! (list* 1 2 3) '(y z)))))
(print (t1 (method () (replace-subsequence! (list* 1 2 3) '(x y z)))))
(print (t1 (method () (replace-subsequence! (list 1 2 3) '(x y) start: 1))))
(print (t1 (method () (replace-subsequence! (list 1 2 3) '(x y) start: 2))))
(print (t1 (method () (replace-subsequence! (vector 1 2 3) '(x y) start: 1.0))))
(print (t1 (method () (replace-subsequence! (vector 1 2 3) '(x) start: -1))))
(print (t1 (method () (replace-subsequence! (vector 1 2 3) '(x) start: 'a))))
(print (t1 (method () (replace-subsequence! (vector 1 2 3) '() start: 9))))
(define v (vector 1 2 3 4))
(print (t1 (method () (replace-subsequence! v v start: 1))))"
  "(z 2 . 3)
(1 2 . 3)
(4 2 . 3)
(#\\x 2 . 3)
\"type-error\"
\"type-error\"
(1 x y)
\"ERR: replace-subsequence!: the sequence is too short\"
#(1 x y)
\"ERR: replace-subsequence!: the sequence is too short\"
\"ERR: replace-subsequence!: the sequence is too short\"
#(1 2 3)
\"ERR: replace-subsequence!: the sequence is too short\"
")
 ;; A range of floats whose last element is too large for a float is
 ;; made: only computing that element is the error.  The count of an
 ;; up-to: bound needs no remainder, which may overflow (Bugs08 L13)
 (range-whose-last-element-overflows
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (* 1e308 10.0))))
(print (try (method () (size (range from: 0.0 by: 1e308 size: 3)))))
(print (try (method () (first (range from: 1e308 by: 1e308 size: 3)))))
(print (try (method () (member? 5 (range from: 0 by: 1e308 size: 3)))))
(print (try (method () (last (range from: 0.0 by: 1e308 size: 3)))))
(print (try (method () (element (range from: 0.0 by: 1e308 size: 3) 1))))
(print (try (method () (as <list> (range from: 0.0 by: 1e308 size: 3)))))
(print (try (method () (reverse (range from: 0.0 by: 1e308 size: 3)))))
(print (try (method () (size (range from: 0.0 by: 1e308 up-to: 1.7e308)))))
(print (try (method () (= (range from: 0.0 by: 1e308 size: 3) (range from: 0.0 by: 1e308 size: 3)))))
(print (try (method () (range from: 0.0 by: 1e308 size: 3))))
(print (try (method () (copy-sequence (range from: 0.0 by: 1e308 size: 3)))))
(print (try (method () (copy-sequence (range from: 0.0 by: 1e308 size: 3) start: 1))))
(print (try (method () (copy-sequence (range from: 0.0 by: 1e308 size: 3) end: 2))))
(print (try (method () (size (range from: 0.0 by: -1e308 up-to: -1.7e308)))))
(print (try (method () (size (range from: 0.0 by: 1e308 through: 1.7e308)))))
(print (try (method () (size (range from: 0.0 by: 1e308 up-to: 2e300)))))
(print (try (method () (list (size (range from: 1 up-to: 10 by: 2)) (last (range from: 1 through: 10 by: 3)) (last (range from: 10 by: -3 through: 0))))))
(print (try (method () (list (size (range from: 0.5 up-to: 3)) (size (range from: 1/2 through: 3)) (last (range from: 1/2 through: 3)) (size (range up-to: -5)) (last (range from: 0.1 by: 0.1 size: 3))))))
(print (try (method () (list (member? 1.7976931348623157e308 (range from: 0.0 by: 1e308 size: 3)) (member? 1e308 (range from: 0.0 by: 1e308 size: 3))))))"
  "\"ERR: arithmetic error: floating-point-overflow\"
3
1.0e308
#f
\"ERR: arithmetic error: floating-point-overflow\"
1.0e308
\"ERR: arithmetic error: floating-point-overflow\"
\"ERR: arithmetic error: floating-point-overflow\"
2
#t
{range 0.0 by 1.0e308 size 3}
{range 0.0 by 1.0e308 size 3}
{range 1.0e308 by 1.0e308 size 2}
{range 0.0 by 1.0e308 size 2}
2
2
1
(5 10 1)
(3 3 5/2 0 0.30000000000000004)
\"ERR: arithmetic error: floating-point-overflow\"
")
 ;; A setter of the library is named (setter x) (Bugs08 L16)
 (library-setter-names
  "(print (list (setter slot-value) (setter element) (setter size)))"
  "({the generic function (setter slot-value)} {the generic function (setter element)} {the generic function (setter size)})
")
 ;; A program's method on a vector class that only calls next-method
 ;; does not change add's or concatenate's result (Bugs07 L4).
 (vector-methods-calling-next-method
  "(define-method add ((v <simple-object-vector>) e) (next-method))
(define-method add ((v <stretchy-vector>) e) (next-method))
(define-method add ((s <byte-string>) e) (next-method))
(define-method concatenate ((v <simple-object-vector>) #rest more) (next-method))
(print (add (vector 1 2) 0))
(print (add (as <stretchy-vector> '(1 2)) 0))
(print (add \"ab\" #\\c))
(print (concatenate (vector 1) (vector 2) '(3)))"
  "#(0 1 2)
{<stretchy-vector> 0 1 2}
\"cab\"
#(1 2 3)
")
 ;; The library's own functions do not call a program's empty?, remove,
 ;; push, push-last or as (Bugs02 B10; Bugs07 L2).
 (library-not-generic-empty-remove-push-as
  "(define-method empty? ((d <deque>)) #t)
(define-method remove ((s <pair>) v #key test count) 'mine)
(define-method push-last ((d <deque>) v) (error \"program's push-last\"))
(define-method push ((d <deque>) v) (error \"program's push\"))
(define-method as ((c (singleton <simple-object-vector>)) (l <pair>)) 'mine)
(print (reduce + 0 (as <deque> '(1 2))))
(print (reduce1 + (as <deque> '(1 2))))
(print (as <pair> (as <deque> '(1 2))))
(print (remove! (list 1 2) 1))
(print (size (as <deque> '(1 2))))
(print (as <list> (concatenate (as <deque> '(1)) '(2))))
(print (as <list> (sort! (as <deque> '(2 1)))))
(print (as <list> (union (as <deque> '(1)) '(2))))
(print (as <list> (reverse (as <deque> '(1 2)))))
(print (concatenate (vector 1) '(2)))
(define t (make <table>))
(set! (element t 'a) 1)
(set! (element t 'b) 2)
(remove-key! t 'a)
(print (size t))
(define sv (as <stretchy-vector> '(1 2 1)))
(remove! sv 1)
(print sv)
(define-class <ps> (<sequence>))
(define-method initial-state ((s <ps>)) 0)
(define-method next-state ((s <ps>) i) (if (< i 1) (+ i 1) #f))
(define-method current-element ((s <ps>) i) (+ i 1))
(define-method class-for-copy ((s <ps>)) <simple-object-vector>)
(define p (make <ps>))
(print (add p 0))
(print (concatenate p '(3)))
(print (reverse p))
(print (sort p test: >))"
  "3
3
(1 2)
(2)
2
(1 2)
(1 2)
(1 2)
(2 1)
#(1 2)
1
{<stretchy-vector> 2}
#(0 1 2)
#(1 2 3)
#(2 1)
#(2 1)
")
 ;; A program's current-element method on lists is called once for each
 ;; element a function walks by the protocol, as map does, and not at all
 ;; where the library walks a list's own pairs: apply, concatenate, sort
 ;; (Bugs07 B5).
 (list-current-element-method-once
  "(define-method current-element ((c <list>) (s <pair>)) (list 'e (car s)))
(define l '(1 2))
(define v #(1 2))
(print (map identity l))
(print (map-as <list> identity v))
(print (map-as <vector> identity l))
(print (concatenate l l))
(print (apply list l))
(print (sort l test: (method (a b) #f)))"
  "((e 1) (e 2))
(1 2)
#((e 1) (e 2))
(1 2 1 2)
(1 2)
(1 2)
")
 ;; Aligning by keys with a table looks each key up by its hash, matching
 ;; with = as before, in the order of the first's keys (Bugs07 B22).
 (table-alignment-by-lookup
  "(define t1 (make <table>))
(define t2 (make <table>))
(for ((i 0 (+ i 1))) ((= i 5)) (set! (element t1 i) (* i 10)))
(for ((i 3 (+ i 1))) ((= i 8)) (set! (element t2 i) i))
(set! (element t2 1.0) 100)
(print (sort (as <list> (map + t1 t2))))
(define v (vector 'a 'b 'c 'd 'e 'f))
(print (map list v t2))
(define n 0)
(do (method (a b) (set! n (+ n a b))) t1 t2)
(print n)
(define keys '())
(do (method (x a) (set! keys (cons a keys))) v t1)
(print (reverse keys))
(define t3 (make <table>))
(set! (element t3 (list 1 2)) 'x)
(set! (element t3 \"k\") 'y)
(define t4 (make <table>))
(set! (element t4 (list 1 2)) 1)
(set! (element t4 \"k\") 2)
(set! (element t4 'other) 3)
(print (sort (map-as <list> (method (a b) b) t3 t4)))"
  "(33 44 110)
#((b 100) (d 3) (e 4) (f 5))
187
(0 10 20 30 40)
(1 2)
")
 ;; When the first collection is a sequence, the keys are visited in
 ;; increasing order, whichever collection's keys bound them.
 (aligned-keys-in-order-after-a-sequence
  "(define t1 (make <table>))
(for ((i 0 (+ i 1))) ((= i 5)) (set! (element t1 i) (* i 10)))
(print (map + (range from: 0) t1))
(define seen '())
(do (method (a b) (set! seen (cons b seen))) (range from: 0) t1)
(print (reverse seen))
(print (map-as <list> list (range from: 0) t1))"
  "(0 11 22 33 44)
(0 10 20 30 40)
((0 0) (1 10) (2 20) (3 30) (4 40))
")
 ;; The library's functions on its own classes call its own code, not
 ;; the generic functions a program may add methods to: any?, choose,
 ;; reduce, map-as, do, size, empty?, push, push-last and pop-last
 ;; (Bugs07 C10).  One program for each set of methods that can be
 ;; defined together.
 (library-calls-not-generic-1
  "(define-method any? ((f <function>) (s <byte-string>) #rest more) #t)
(print (add-new \"abc\" #\\z))
(print (add-new! \"abc\" #\\z))
(print (union \"ab\" \"bc\"))
(define-method choose ((f <function>) (s <simple-object-vector>)) (vector))
(print (intersection (vector 1 2) '(2 3)))
(print (union (vector 1 2) (vector 2 3)))
(define-method reduce ((f <function>) init (s <list>)) init)
(print (concatenate-as <vector> '(1 2) '(3)))
(print (concatenate '(1 2) '(3)))
(define-method map-as ((c <class>) (f <function>) (s <deque>) #rest more) 'mine)
(print (map identity (as <deque> '(1 2))))
(print (as <deque> (as <deque> '(3 4))))
(define-method do ((f <function>) (s <stretchy-vector>) #rest more) #f)
(define-method map-as ((c <class>) (f <function>) (s <list>) #rest more) 'mine)
(print (choose-by even? (as <stretchy-vector> '(1 2 3 4)) (as <stretchy-vector> '(a b c d))))
(print (as <vector> '(1 2)))
(print (as <stretchy-vector> '(1 2)))"
  "\"zabc\"
\"zabc\"
\"abc\"
#(2)
#(1 2 3)
#(1 2 3)
(1 2 3)
{<deque> 1 2}
{<deque> 3 4}
{<stretchy-vector> b d}
#(1 2)
{<stretchy-vector> 1 2}
")
 (library-calls-not-generic-2
  "(define-method size ((v <simple-object-vector>)) 1)
(print (map-into (vector 0 0 0) identity '(1 2 3)))
(print (vector 1 2 3))
(define-method empty? ((d <deque>)) #t)
(define-method empty? ((d <array>)) #t)
(define-method empty? ((d <stretchy-vector>)) #t)
(print (as <deque> '(1 2)))
(print (make <array> dimensions: '(2 2) fill: 0))
(print (as <stretchy-vector> '(1 2)))"
  "#(1 2 3)
#(1 2 3)
{<deque> 1 2}
{<array> 0 0 0 0}
{<stretchy-vector> 1 2}
")
 (library-calls-not-generic-3
  "(define-method size ((r <range>)) #f)
(print (concatenate '(9) (range from: 0 up-to: 3)))
(print (concatenate-as <list> '(9) (range from: 0 up-to: 3)))
(print (as <table> (range from: 0 up-to: 3)))
(define-method size ((v <simple-object-vector>)) #f)
(print (replace-subsequence! (list 1 2 3) (vector 9)))"
  "(9 0 1 2)
(9 0 1 2)
{table 0 => 0 1 => 1 2 => 2}
(9 2 3)
")
 (library-calls-not-generic-4
  "(define d (as <deque> '(1 2)))
(define-method push ((d <deque>) x) (error \"my push\"))
(define-method push-last ((d <deque>) x) (error \"my push-last\"))
(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (add d 0))))
(print (try (method () (add! d 0))))
(print (try (method () (remove! d 1))))
(print (try (method () (as <deque> '(5 6)))))
(define-method pop-last ((d <deque>)) (error \"my pop-last\"))
(define e (as <deque> '(1 2 3)))
(set! (size e) 1)
(print e)
(set! (size e) 3)
(print e)
(print (try (method () (concatenate e '(4)))))
(print (try (method () (reverse e))))"
  "{<deque> 0 1 2}
{<deque> 0 1 2}
{<deque> 0 2}
{<deque> 5 6}
{<deque> 1}
{<deque> 1 #f #f}
{<deque> 1 #f #f 4}
{<deque> #f #f 1}
")
 ;; as <table> and as <range> of a circular list are the error "the list is
 ;; circular", as for the other classes (Bugs08 B1)
 (as-table-or-range-of-a-circular-list
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define c (bind ((x (list 1 2))) (set! (cdr (cdr x)) x) x))
(print (try (method () (as <table> c))))
(print (try (method () (as <range> c))))
(print (try (method () (as <table> (range from: 0)))))
(print (try (method () (as <range> (list 1 2 3)))))
(print (try (method () (as <table> (list 'a 'b)))))
(print 'after)"
  "\"ERR: as: the list is circular\"
\"ERR: as: the list is circular\"
\"ERR: as: the range is unbounded\"
{range 1 by 1 size 3}
{table 0 => a 1 => b}
after
")
 ;; map-into a table from sources that all have no end is an error, as
 ;; map gives (Bugs08 B2)
 (map-into-a-table-without-end
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define c (bind ((x (list 1 2))) (set! (cdr (cdr x)) x) x))
(print (try (method () (map-into (make <table>) - (range from: 0)))))
(print (try (method () (map-into (make <table>) - c))))
(print (try (method () (map-into (make <table>) + (range from: 0) c))))
(print (try (method () (map-into (make <table>) + (range from: 0) (list 5 6)))))
(print (try (method () (map-into (make <table>) - (vector 1 2)))))
(print 'after)"
  "\"ERR: map-into: the range is unbounded\"
\"ERR: map-into: the list is circular\"
\"ERR: map-into: the range is unbounded\"
{table 0 => 5 1 => 7}
{table 0 => -1 1 => -2}
after
")
 ;; shallow-copy of one of the library's streams is refused: a copy would
 ;; share its buffer or file (Bugs08 B11)
 (shallow-copy-of-a-stream
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (bind ((s (make <string-stream>)) (c (begin (format s \"ab\") (shallow-copy s)))) (format c \"cd\") (list (stream-contents s) (stream-contents c))))))
(print (try (method () (shallow-copy *standard-output*))))
(print (try (method () (shallow-copy *standard-error*))))
(print (try (method () (class-for-copy (make <string-stream>)))))"
  "\"ERR: shallow-copy: cannot copy: {stream}\"
\"ERR: shallow-copy: cannot copy: {stream}\"
\"ERR: shallow-copy: cannot copy: {stream}\"
{the class <string-stream>}
")
 ;; slot-value's setter, and print-object, say what is wrong with their
 ;; arguments; a dotted list is = to another sequence until the walk reaches
 ;; its tail (Bugs08 B15)
 (argument-messages-and-dotted-equality
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <k> (<object>) (a init-value: 1))
(define k (make <k>))
(print (try (method () (slot-value k 5))))
(print (try (method () (set! (slot-value k 5) 1))))
(print (try (method () (slot-value 5 6))))
(print (try (method () (set! (slot-value 5 6) 1))))
(print (try (method () (slot-value 5 (aref (slot-descriptors <k>) 0)))))
(print (try (method () (set! (slot-value 5 (aref (slot-descriptors <k>) 0)) 1))))
(print (try (method () (print-object 1 2 3))))
(print (try (method () (print-object 1 #t #f))))
(print (try (method () (print-object \"x\" 'a #t))))
(print (try (method () (= '(1 . 2) \"   \"))))
(print (try (method () (= \"   \" '(1 . 2)))))
(print (try (method () (= '(1 2 . 3) \"ab\"))))
(print (try (method () (= '(1 2 . 3) '(1 2 . 3)))))
(print (try (method () (= '(1 2 . 3) '(1 2 . 4)))))
(print (try (method () (= '(1 2 . 3) (vector 1 2)))))
(print (try (method () (= (vector 1 2) '(1 2 . 3)))))
(print (try (method () (= '(1 2 . 3) '(1 2)))))
(print (try (method () (= '(1 2) '(1 2 . 3)))))
(print (try (method () (= '(1 . 2) \"a\"))))
(print (try (method () (= '(1 . 2) (range from: 1 size: 1)))))"
  "\"ERR: not a slot descriptor: 5\"
\"ERR: not a slot descriptor: 5\"
\"ERR: not a slot descriptor: 6\"
\"ERR: not a slot descriptor: 6\"
\"ERR: slot-value: the object does not have the slot: 5\"
\"ERR: slot-value: the object does not have the slot: 5\"
\"ERR: not a stream: 2\"
\"ERR: not a stream: #t\"
\"ERR: not a stream: a\"
#f
#f
#f
#t
#f
\"ERR: 3 is not an instance of {the class <list>}\"
\"ERR: 3 is not an instance of {the class <list>}\"
#f
#f
#f
\"ERR: 2 is not an instance of {the class <list>}\"
")
 ;; A program's collection that lacks part of the protocol gives the same
 ;; errors: the library makes a copy of a class as the compiled library does
 ;; (Bugs08 B14)
 (incomplete-protocol-messages
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <rs> (<sequence>) (items init-value: '(1 2)))
(define-method initial-state ((s <rs>)) (if (empty? (items s)) #f (items s)))
(define-method next-state ((s <rs>) st) (if (empty? (cdr st)) #f (cdr st)))
(define-method current-element ((s <rs>) st) (car st))
(define-class <cc> (<collection>) (items init-value: '(1 2)))
(define-method initial-state ((s <cc>)) (if (empty? (items s)) #f (items s)))
(define-method next-state ((s <cc>) st) (if (empty? (cdr st)) #f (cdr st)))
(define-method current-element ((s <cc>) st) (car st))
(define rs (make <rs>))
(define cc (make <cc>))
(print (try (method () (map - rs))))
(print (try (method () (add rs 3))))
(print (try (method () (map - cc))))
(print (try (method () (element cc 0))))
(print (try (method () (key-sequence cc))))
(print (try (method () (class-for-copy rs))))
(print (try (method () (map-as <list> - rs))))
(print (try (method () (map-as <rs> - rs))))
(print (try (method () (reverse rs))))
(print (try (method () (element rs 1))))
(print (try (method () (key-sequence rs))))
(print (try (method () (copy-sequence rs))))
(print (try (method () (concatenate rs '(3)))))
(print (try (method () (as <rs> '(1 2)))))
(print (try (method () (make <rs> size: 2))))
(print (try (method () (as <cc> '(1 2)))))
(print (try (method () (shallow-copy rs))))
(print (try (method () (remove rs 1))))
(print (try (method () (choose odd? rs))))
(print (try (method () (map-as <cc> - rs))))
(print (try (method () (map-as <vector> - cc))))"
  "\"ERR: map-as: the class is not a mutable collection: {the class <rs>}\"
\"ERR: keyword argument not accepted: size:\"
\"ERR: map-as: the class is not a mutable collection: {the class <cc>}\"
\"ERR: no applicable method for element\"
\"ERR: no applicable method for key-sequence\"
{the class <rs>}
(-1 -2)
\"ERR: map-as: the class is not a mutable collection: {the class <rs>}\"
\"ERR: keyword argument not accepted: size:\"
2
{range 0 by 1 size 2}
\"ERR: keyword argument not accepted: size:\"
\"ERR: concatenate-as: the class is not a mutable sequence: {the class <rs>}\"
\"ERR: as: (1 2) cannot be converted to {the class <rs>}\"
\"ERR: keyword argument not accepted: size:\"
\"ERR: as: (1 2) cannot be converted to {the class <cc>}\"
\"ERR: keyword argument not accepted: size:\"
\"ERR: keyword argument not accepted: size:\"
\"ERR: keyword argument not accepted: size:\"
\"ERR: map-as: the class is not a mutable collection: {the class <cc>}\"
\"ERR: no applicable method for key-sequence\"
")
 ;; The library calls its own instance?, not a program's method on it
 ;; (Bugs08 L5)
 (library-calls-its-own-instance-p
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-method instance? ((x <list>) (c <class>)) #f)
(print (try (method () (concatenate '(1) '(2)))))
(print (try (method () (apply + '(1 2)))))
(print (try (method () (map + '(1 2) '(3 4)))))
(print (try (method () (check-type '(1) <list>))))
(print (try (method () (as <list> '(1 2)))))
(print (try (method () (as <pair> '(1 2)))))"
  "(1 2)
3
(4 6)
(1)
(1 2)
(1 2)
")
 ;; The library calls its own instance? and object-class, not a program's
 ;; methods on them (Bugs08 L5)
 (library-calls-its-own-object-class
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-method instance? ((x <integer>) (c <class>)) #f)
(define-method object-class ((x <deque>)) <integer>)
(print (try (method () (range from: 1 up-to: 3))))
(print (try (method () (as <range> '(1 2 3)))))
(print (try (method () (as <deque> (as <deque> '(1 2))))))
(print (try (method () (shallow-copy (as <deque> '(1 2))))))
(print (try (method () (class-for-copy (as <deque> '(1 2))))))"
  "{range 1 by 1 size 2}
{range 1 by 1 size 3}
{<deque> 1 2}
{<deque> 1 2}
{the class <deque>}
")
 ;; shallow-copy calls the library's slot-initialized?, not a program's
 ;; method on it (Bugs08 L5)
 (library-calls-its-own-slot-initialized-p
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <a> (<object>) (x init-value: 1 init-keyword: x:))
(define-class <b> (<a>) (y init-value: 2))
(define-method class-for-copy ((b <b>)) <a>)
(define-method slot-initialized? ((i <b>) g) #f)
(print (try (method () (x (shallow-copy (make <b> x: 7))))))
(print (try (method () (slot-initialized? (make <b>) x))))"
  "7
#f
")
 ;; A program's current-element on library vectors, deques, strings, arrays
 ;; and tables: printing and the copying functions read them as the library
 ;; does, and nothing is transformed twice (Bugs08 B5, Bugs09 B1)
 (current-element-on-library-sequences
  "(define-method p (f) (format #t \"~s~%\" (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method current-element ((v <simple-object-vector>) (i <integer>)) (list 'e (element v i)))
(define-method current-element ((v <deque>) (i <integer>)) (list 'e (element v i)))
(define-method current-element ((v <stretchy-vector>) (i <integer>)) (list 'e (element v i)))
(define-method current-element ((v <byte-string>) (i <integer>)) #\\e)
(define-method current-element ((a <array>) (i <integer>)) 'e)
(define-method current-element ((t <table>) s) 'e)
(define v (vector 1 2))
(define d (as <deque> '(1 2)))
(define s (as <stretchy-vector> '(1 2)))
(define b \"ab\")
(define t (make <table>))
(set! (element t 0) 'a)
(p (method () (list d s (make <array> dimensions: '(1 2) fill: 0) t)))
(p (method () (map identity d)))
(p (method () (map identity s)))
(p (method () (copy-sequence v)))
(p (method () (copy-sequence d)))
(p (method () (copy-sequence b)))
(p (method () (shallow-copy v)))
(p (method () (shallow-copy b)))
(p (method () (reverse v)))
(p (method () (reverse d)))
(p (method () (reverse s)))
(p (method () (reverse b)))
(p (method () (reverse! (vector 2 1))))
(p (method () (reverse! (as <stretchy-vector> '(2 1)))))
(p (method () (reverse! (as <deque> '(2 1)))))
(p (method () (add v 9)))
(p (method () (add d 9)))
(p (method () (add s 9)))
(p (method () (add b #\\z)))
(p (method () (add-new v 1)))
(p (method () (add-new d 1)))
(p (method () (apply list v)))
(p (method () (apply list d)))
(p (method () (concatenate v v)))
(p (method () (choose (always #t) s)))"
  "({<deque> 1 2} {<stretchy-vector> 1 2} {<array> 0 0} {table 0 => a})
{<deque> 1 2}
{<stretchy-vector> 1 2}
#(1 2)
{<deque> 1 2}
\"ab\"
#(1 2)
\"ab\"
#(2 1)
{<deque> 2 1}
{<stretchy-vector> 2 1}
\"ba\"
#(1 2)
{<stretchy-vector> 1 2}
{<deque> 1 2}
#(9 1 2)
{<deque> 9 1 2}
{<stretchy-vector> 1 2 9}
\"zab\"
#(1 2)
{<deque> 1 2}
(1 2)
(1 2)
#(1 2 1 2)
{<stretchy-vector> 1 2}
")
 ;; A program's member?, key-sequence and intersection methods on lists,
 ;; ranges and tables: the library aligns keys and intersects by its own
 ;; (Bugs08 B6)
 (library-ignores-member-and-key-methods
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method member? (v (l <list>) #key test) #f)
(define-method member? (v (r <range>) #key test) #f)
(define-method key-sequence ((t <table>)) '())
(define-method intersection ((a <list>) (b <range>) #key test) '())
(define t (make <table>))
(set! (element t 0) 'a)
(set! (element t 1) 'b)
(define t2 (make <table>))
(set! (element t2 0) 1)
(p 1 (method () (intersection (vector 1 2) '(2 3))))
(p 2 (method () (map list t t)))
(p 3 (method () (map list t (vector 1 2))))
(p 4 (method () (intersection (range from: 0.0 up-to: 5.0) (range from: 3.0 up-to: 9.0))))
(p 5 (method () (map list t2 (range from: 0))))
(p 6 (method () (as <table> t)))
(p 7 (method () (= t (as <table> (list 'a 'b)))))
(p 8 (method () (list (member? 2 '(2)) (member? 1 (range from: 0)) (key-sequence t)
                      (intersection '(1) (range from: 0)))))"
  "1: #(2)
2: {table 0 => (a a) 1 => (b b)}
3: {table 0 => (a 1) 1 => (b 2)}
4: {range 3.0 by 1 size 2}
5: {table 0 => (1 0)}
6: {table 0 => a 1 => b}
7: #t
8: (#f #f () ())
")
 ;; A program's copy-sequence on ranges, map-as on arrays, as on byte
 ;; strings and current-element on ranges: the library's intersection,
 ;; shallow-copy, as and key reading use its own (Bugs08 B6)
 (library-ignores-copy-and-as-methods
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method copy-sequence ((r <range>) #key start end) 'mine)
(define-method map-as ((c <class>) (f <function>) (a <array>) #rest m) 'mine)
(define-method as ((c (singleton <byte-string>)) (s <byte-string>)) \"mine\")
(define-method current-element ((v <range>) (i <integer>)) 'e)
(define t (make <table>))
(set! (element t 0) 'a)
(p 1 (method () (intersection (range from: 1 by: 0 size: 3) (range from: 0 up-to: 5))))
(p 2 (method () (shallow-copy (make <array> dimensions: '(2 2) fill: 0))))
(p 3 (method () (as <byte-string> 'abc)))
(p 4 (method () (as <table> (vector 1 2))))
(p 5 (method () (map list (vector 1 2) t)))
(p 6 (method () (= (vector 'a) t)))
(p 7 (method () (list (copy-sequence (range from: 0 up-to: 2)) (as <byte-string> \"x\"))))"
  "1: {range 1 by 0 size 3}
2: {<array> 0 0 0 0}
3: \"abc\"
4: {table 0 => 1 1 => 2}
5: #((1 a))
6: #t
7: (mine \"mine\")
")
 ;; A program's range method: the library makes its key sequences and
 ;; ranges by its own (Bugs08 B6)
 (library-ignores-range-method
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method range (#key from up-to through by size) '())
(define t (make <table>))
(set! (element t 0) 'a)
(set! (element t 1) 'b)
(p 1 (method () (key-sequence (vector 1 2))))
(p 2 (method () (map list t (vector 1 2))))
(p 3 (method () (= (vector 'a 'b) t)))
(p 4 (method () (as <table> \"xy\")))
(p 5 (method () (range from: 1)))"
  "1: {range 0 by 1 size 2}
2: {table 0 => (a 1) 1 => (b 2)}
3: #t
4: {table 0 => #\\x 1 => #\\y}
5: ()
")
 ;; A program's make methods on the library's collection classes: as, map,
 ;; copy-sequence, reverse and shallow-copy make the library's own; the
 ;; program's own make calls get its method (Bugs08 B6)
 ;; The library counts count: and skip: with its own comparison, not a
 ;; program's binary< (Bugs09 L3); sort's default test is <, so it changes
 (library-counts-ignore-binary-less-methods
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method binary< ((a <integer>) (b <integer>)) #f)
(p 1 (method () (remove (list 1 2 1 1) 1 count: 1)))
(p 2 (method () (remove! (list 1 2 1 1) 1 count: 2)))
(p 3 (method () (remove (vector 1 2 1 1) 1 count: 1)))
(p 4 (method () (find-key (list 1 2 1 1) odd? skip: 1)))
(p 5 (method () (replace-elements! (list 1 2 1 1) odd? (method (x) 0) count: 1)))
(p 6 (method () (replace-elements! (vector 1 2 1 1) odd? (method (x) 0) count: 2)))
(p 7 (method () (remove (list 1 2 1) 1 count: \"x\")))
(p 8 (method () (sort (list 3 1 2))))"
  "1: (2 1 1)
2: (2 1)
3: #(2 1 1)
4: 2
5: (0 2 1 1)
6: #(0 2 0 1)
7: \"ERR: no applicable method for binary<\"
8: (3 1 2)
")
 ;; make of <vector> or <string> makes the library's own vector or string,
 ;; whatever a program's make on the concrete class does (Bugs09 L5)
 (library-makes-its-own-vectors-and-strings
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method make ((k (singleton <simple-object-vector>)) #rest r) 'mine-sov)
(define-method make ((k (singleton <byte-string>)) #rest r) 'mine-bs)
(define-method make ((k (singleton <unicode-string>)) #rest r) 'mine-us)
(p 1 (method () (map-as <vector> identity '(1 2))))
(p 2 (method () (concatenate-as <vector> '(1) '(2))))
(p 3 (method () (make <vector> size: 2)))
(p 4 (method () (make <string> size: 2)))
(p 5 (method () (map-as <string> identity '(#\\a))))
(p 6 (method () (concatenate-as <string> '(#\\a) '(#\\b))))
(p 7 (method () (size (make <string> size: 1 fill: (as <character> 955)))))
(p 8 (method () (make <simple-object-vector> size: 2)))"
  "1: #(1 2)
2: #(1 2)
3: #(#f #f)
4: \"  \"
5: \"a\"
6: \"ab\"
7: 1
8: mine-sov
")
 ;; Printing reads the library's own stretchy vectors and deques directly,
 ;; their emptiness too, not by a program's initial-state (Bugs09 C1)
 (printing-ignores-initial-state-methods
  "(define s (as <stretchy-vector> '(1 2)))
(define d (as <deque> '(1 2)))
(define n 0)
(define-method initial-state ((c <stretchy-vector>)) #f)
(define-method initial-state ((c <deque>)) (set! n (+ n 1)) (next-method))
(print s)
(print (format #f \"~a\" s))
(print d)
(print (list (as <stretchy-vector> '()) (as <deque> '())))
(print n)"
  "{<stretchy-vector> 1 2}
\"{<stretchy-vector> 1 2}\"
{<deque> 1 2}
({<stretchy-vector>} {<deque>})
0
")
 ;; =hash reads the library's own lists, deques, stretchy vectors and
 ;; tables directly, not by a program's current-element (Bugs09 L4)
 (hash-ignores-current-element-methods
  "(define calls 0)
(define-method current-element ((c <pair>) s) (set! calls (+ calls 1)) (list 'e (next-method)))
(define-method current-element ((c <deque>) (s <integer>)) (set! calls (+ calls 1)) (list 'e (next-method)))
(define-method current-element ((c <stretchy-vector>) (s <integer>)) (set! calls (+ calls 1)) (list 'e (next-method)))
(define-method current-element ((c <table>) (s <pair>)) (set! calls (+ calls 1)) (list 'e (next-method)))
(define t (make <table>))
(set! (element t 0) 1)
(print (= (=hash (as <deque> (vector 1 2))) (=hash (vector 1 2))))
(print (= (=hash (as <stretchy-vector> (vector 1 2))) (=hash (vector 1 2))))
(print (= (=hash t) (=hash (vector 1))))
(define k (make <table>))
(set! (element k (list 1 2)) 'x)
(print (element k (list 1 2)))
(print (handler-case (begin (=hash (list 1 2)) 'hashed) ((<error>) 'failed)))
(print calls)"
  "#t
#t
#t
x
hashed
0
")
 (library-ignores-make-methods
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method make ((c (singleton <deque>)) #rest r) 'made)
(define-method make ((c (singleton <table>)) #rest r) 'made)
(define-method make ((c (singleton <simple-object-vector>)) #rest r) 'made)
(define-method make ((c (singleton <stretchy-vector>)) #rest r) 'made)
(define-method make ((c (singleton <byte-string>)) #rest r) 'made)
(define-method make ((c (singleton <array>)) #rest r) 'made)
(p 1 (method () (as <deque> '(1 2))))
(p 2 (method () (as <table> '(1 2))))
(p 3 (method () (as <simple-object-vector> '(1 2))))
(p 4 (method () (as <stretchy-vector> '(1 2))))
(p 5 (method () (as <byte-string> '(#\\a))))
(p 6 (method () (map identity (vector 1 2))))
(p 7 (method () (copy-sequence (as <deque> '(1 2)))))
(p 8 (method () (vector 1 2)))
(p 9 (method () (concatenate \"a\" \"b\")))
(p 10 (method () (reverse (as <stretchy-vector> '(1 2)))))
(p 11 (method () (map-as <table> identity (vector 5 6))))
(p 12 (method () (shallow-copy (as <table> '(1 2)))))
(p 13 (method () (map list (vector 1 2) (as <deque> '(3 4)))))
(p 14 (method () (list (make <deque>) (make <table>) (make <array> dimensions: '(2)))))"
  "1: {<deque> 1 2}
2: {table 0 => 1 1 => 2}
3: #(1 2)
4: {<stretchy-vector> 1 2}
5: \"a\"
6: #(1 2)
7: {<deque> 1 2}
8: #(1 2)
9: \"ab\"
10: {<stretchy-vector> 2 1}
11: {table 0 => 5 1 => 6}
12: {table 0 => 1 1 => 2}
13: #((1 3) (2 4))
14: (made made made)
")
 ;; A program's element and size methods on <list> are called for the
 ;; library's lists, as no library method is more specific (Bugs08 B7)
 (program-methods-on-list
  "(define-method element ((l <list>) k #key default) 'mine)
(define-method size ((l <list>)) 'mine)
(print (list (element '(1 2 3) 1) (first '(1 2 3)) (second (list 1 2 3)) (third '(1 2 3))
             (element '() 0) (size '()) (size '(1))))
(define-method element ((l <pair>) k #key default) 'pair)
(print (list (element '(1 2 3) 1) (first '(1 2 3)) (element '() 0)))"
  "(mine mine mine mine mine mine mine)
(pair pair mine)
")
 ;; A program's methods on <vector>: which are called for the library's
 ;; vectors and strings, the same in both implementations (Bugs08 B7); the
 ;; library's add and concatenate use its own class-for-copy (Bugs09 B5)
 (program-methods-on-vector
  "(define-method p (n l) (format #t \"~a: ~s~%\" n l))
(define-method m? (f) (handler-case (if (id? (f) (quote mine)) (quote mine) (quote lib)) ((<error> condition: c) (quote err))))
(define-method size ((x <vector>)) 'mine)
(define-method empty? ((x <vector>)) 'mine)
(define-method copy-sequence ((x <vector>) #key start end) 'mine)
(define-method fill! ((x <vector>) v #key start end) 'mine)
(define-method reverse! ((x <vector>)) 'mine)
(define-method concatenate ((x <vector>) #rest more) 'mine)
(define-method add ((x <vector>) e) 'mine)
(define-method sort! ((x <vector>) #key test stable) 'mine)
(define-method reverse ((x <vector>)) 'mine)
(define-method remove! ((x <vector>) e #key test count) 'mine)
(define-method element ((x <vector>) k #key default) 'mine)
(define-method class-for-copy ((x <vector>)) 'mine)
(p \"vec\" (list (m? (method () (size (vector 1 2)))) (m? (method () (empty? (vector 1 2)))) (m? (method () (copy-sequence (vector 1 2)))) (m? (method () (fill! (vector 1 2) #\\a))) (m? (method () (reverse! (vector 1 2)))) (m? (method () (concatenate (vector 1 2)))) (m? (method () (add (vector 1 2) #\\a))) (m? (method () (sort! (vector 1 2)))) (m? (method () (reverse (vector 1 2)))) (m? (method () (remove! (vector 1 2) #\\a))) (m? (method () (element (vector 1 2) 0))) (m? (method () (class-for-copy (vector 1 2))))))
(p \"sv\" (list (m? (method () (size (as <stretchy-vector> '(1 2))))) (m? (method () (empty? (as <stretchy-vector> '(1 2))))) (m? (method () (copy-sequence (as <stretchy-vector> '(1 2))))) (m? (method () (fill! (as <stretchy-vector> '(1 2)) #\\a))) (m? (method () (reverse! (as <stretchy-vector> '(1 2))))) (m? (method () (concatenate (as <stretchy-vector> '(1 2))))) (m? (method () (add (as <stretchy-vector> '(1 2)) #\\a))) (m? (method () (sort! (as <stretchy-vector> '(1 2))))) (m? (method () (reverse (as <stretchy-vector> '(1 2))))) (m? (method () (remove! (as <stretchy-vector> '(1 2)) #\\a))) (m? (method () (element (as <stretchy-vector> '(1 2)) 0))) (m? (method () (class-for-copy (as <stretchy-vector> '(1 2)))))))
(p \"str\" (list (m? (method () (size (copy-sequence \"ab\")))) (m? (method () (empty? (copy-sequence \"ab\")))) (m? (method () (copy-sequence (copy-sequence \"ab\")))) (m? (method () (fill! (copy-sequence \"ab\") #\\a))) (m? (method () (reverse! (copy-sequence \"ab\")))) (m? (method () (concatenate (copy-sequence \"ab\")))) (m? (method () (add (copy-sequence \"ab\") #\\a))) (m? (method () (sort! (copy-sequence \"ab\")))) (m? (method () (reverse (copy-sequence \"ab\")))) (m? (method () (remove! (copy-sequence \"ab\") #\\a))) (m? (method () (element (copy-sequence \"ab\") 0))) (m? (method () (class-for-copy (copy-sequence \"ab\"))))))
(p \"ustr\" (list (m? (method () (size (as <unicode-string> \"ab\")))) (m? (method () (empty? (as <unicode-string> \"ab\")))) (m? (method () (copy-sequence (as <unicode-string> \"ab\")))) (m? (method () (fill! (as <unicode-string> \"ab\") #\\a))) (m? (method () (reverse! (as <unicode-string> \"ab\")))) (m? (method () (concatenate (as <unicode-string> \"ab\")))) (m? (method () (add (as <unicode-string> \"ab\") #\\a))) (m? (method () (sort! (as <unicode-string> \"ab\")))) (m? (method () (reverse (as <unicode-string> \"ab\")))) (m? (method () (remove! (as <unicode-string> \"ab\") #\\a))) (m? (method () (element (as <unicode-string> \"ab\") 0))) (m? (method () (class-for-copy (as <unicode-string> \"ab\"))))))"
  "vec: (lib lib lib lib mine mine mine mine lib mine lib mine)
sv: (lib mine mine mine mine mine lib mine mine lib lib mine)
str: (lib lib lib mine mine lib mine mine mine mine lib mine)
ustr: (lib lib lib mine mine mine mine mine mine mine lib mine)
")
 ;; A program's methods on <string> and <sequence>: which are called for the
 ;; library's strings, ranges, lists and deques (Bugs08 B7); the library's
 ;; concatenate uses its own class-for-copy (Bugs09 B5)
 (program-methods-on-string-and-sequence
  "(define-method p (n l) (format #t \"~a: ~s~%\" n l))
(define-method m? (f) (handler-case (if (id? (f) (quote mine)) (quote mine) (quote lib)) ((<error> condition: c) (quote err))))
(define-method size ((x <string>)) 'mine)
(define-method empty? ((x <string>)) 'mine)
(define-method copy-sequence ((x <string>) #key start end) 'mine)
(define-method reverse ((x <string>)) 'mine)
(define-method reverse! ((x <string>)) 'mine)
(define-method class-for-copy ((x <string>)) 'mine)
(define-method concatenate ((x <string>) #rest more) 'mine)
(define-method add ((x <string>) e) 'mine)
(define-method element ((x <string>) k #key default) 'mine)
(define-method sort ((x <sequence>) #key test stable) 'mine)
(define-method concatenate ((x <sequence>) #rest more) 'mine)
(define-method add ((x <sequence>) e) 'mine)
(define-method empty? ((x <sequence>)) 'mine)
(p \"str\" (list (m? (method () (size (copy-sequence \"ab\")))) (m? (method () (empty? (copy-sequence \"ab\")))) (m? (method () (copy-sequence (copy-sequence \"ab\")))) (m? (method () (reverse (copy-sequence \"ab\")))) (m? (method () (reverse! (copy-sequence \"ab\")))) (m? (method () (class-for-copy (copy-sequence \"ab\")))) (m? (method () (concatenate (copy-sequence \"ab\")))) (m? (method () (add (copy-sequence \"ab\") #\\a))) (m? (method () (element (copy-sequence \"ab\") 0))) (m? (method () (sort (copy-sequence \"ab\"))))))
(p \"ustr\" (list (m? (method () (size (as <unicode-string> \"ab\")))) (m? (method () (empty? (as <unicode-string> \"ab\")))) (m? (method () (copy-sequence (as <unicode-string> \"ab\")))) (m? (method () (reverse (as <unicode-string> \"ab\")))) (m? (method () (reverse! (as <unicode-string> \"ab\")))) (m? (method () (class-for-copy (as <unicode-string> \"ab\")))) (m? (method () (concatenate (as <unicode-string> \"ab\")))) (m? (method () (add (as <unicode-string> \"ab\") #\\a))) (m? (method () (element (as <unicode-string> \"ab\") 0))) (m? (method () (sort (as <unicode-string> \"ab\"))))))
(p \"range\" (list (m? (method () (size (range from: 0 up-to: 2)))) (m? (method () (empty? (range from: 0 up-to: 2)))) (m? (method () (copy-sequence (range from: 0 up-to: 2)))) (m? (method () (reverse (range from: 0 up-to: 2)))) (m? (method () (reverse! (range from: 0 up-to: 2)))) (m? (method () (class-for-copy (range from: 0 up-to: 2)))) (m? (method () (concatenate (range from: 0 up-to: 2)))) (m? (method () (add (range from: 0 up-to: 2) #\\a))) (m? (method () (element (range from: 0 up-to: 2) 0))) (m? (method () (sort (range from: 0 up-to: 2))))))
(p \"list\" (list (m? (method () (size (list 1 2)))) (m? (method () (empty? (list 1 2)))) (m? (method () (copy-sequence (list 1 2)))) (m? (method () (reverse (list 1 2)))) (m? (method () (reverse! (list 1 2)))) (m? (method () (class-for-copy (list 1 2)))) (m? (method () (concatenate (list 1 2)))) (m? (method () (add (list 1 2) #\\a))) (m? (method () (element (list 1 2) 0))) (m? (method () (sort (list 1 2))))))
(p \"deque\" (list (m? (method () (size (as <deque> '(1 2))))) (m? (method () (empty? (as <deque> '(1 2))))) (m? (method () (copy-sequence (as <deque> '(1 2))))) (m? (method () (reverse (as <deque> '(1 2))))) (m? (method () (reverse! (as <deque> '(1 2))))) (m? (method () (class-for-copy (as <deque> '(1 2))))) (m? (method () (concatenate (as <deque> '(1 2))))) (m? (method () (add (as <deque> '(1 2)) #\\a))) (m? (method () (element (as <deque> '(1 2)) 0))) (m? (method () (sort (as <deque> '(1 2)))))))"
  "str: (lib lib lib mine mine mine lib mine lib mine)
ustr: (lib lib lib mine mine mine mine mine lib mine)
range: (lib lib lib lib lib lib mine mine lib mine)
list: (lib lib lib lib lib lib mine lib lib mine)
deque: (lib mine lib lib lib lib mine lib lib mine)
")
 ;; reverse!, sort!, fill! and remove! read and write the library's own
 ;; sequences as the library does, not by a program's methods on their
 ;; iteration protocol (Bugs08 B7, Bugs09 B1)
 (library-writes-its-own-sequences
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method current-element ((v <stretchy-vector>) (i <integer>)) (list 's (element v i)))
(define-method current-element ((v <deque>) (i <integer>)) (list 'd (element v i)))
(define-method (setter current-element) ((v <simple-object-vector>) (i <integer>) x) (set! (element v i) (list 'w x)))
(define-method (setter current-element) ((v <stretchy-vector>) (i <integer>) x) (set! (element v i) (list 'w x)))
(define-method (setter current-element) ((v <deque>) (i <integer>) x) (set! (element v i) (list 'w x)))
(define-method (setter current-element) ((v <byte-string>) (i <integer>) x) (set! (element v i) (as-uppercase x)))
(define-method f (n) (list (vector 3 1 2) (as <stretchy-vector> '(3 1 2)) (as <deque> '(3 1 2)) (copy-sequence \"cab\")))
(define-method each (name g) (for ((l (f 0) (cdr l)) (i 0 (+ i 1))) ((empty? l)) (p (format #f \"~a ~a\" name i) (method () (g (car l))))))
(define-method key (a) (if (instance? a <character>) (as <integer> a) (if (instance? a <list>) (second a) a)))
(each \"reverse!\" (method (s) (reverse! s) s))
(each \"sort!\" (method (s) (sort! s test: (method (a b) (< (key a) (key b)))) s))
(each \"fill!\" (method (s) (fill! s (element s 0) start: 1) s))
(each \"remove!\" (method (s) (remove! s (element s 1) test: (method (a b) (= (key a) (key b))))))"
  "reverse! 0: #(2 1 3)
reverse! 1: {<stretchy-vector> 2 1 3}
reverse! 2: {<deque> 2 1 3}
reverse! 3: \"bac\"
sort! 0: #(1 2 3)
sort! 1: {<stretchy-vector> 1 2 3}
sort! 2: {<deque> 1 2 3}
sort! 3: \"abc\"
fill! 0: #(3 3 3)
fill! 1: {<stretchy-vector> 3 3 3}
fill! 2: {<deque> 3 3 3}
fill! 3: \"ccc\"
remove! 0: #(3 2)
remove! 1: {<stretchy-vector> 3 2}
remove! 2: {<deque> 3 2}
remove! 3: \"cb\"
")
 ;; The library reads its own collections other than lists by its own
 ;; iteration protocol, whose methods are on the same classes in both;
 ;; a program's methods on it change only the program's own calls, and
 ;; next-method of one that replaces a library method is #f (Bugs09 B1, B7)
 (library-reads-its-own-iteration-protocol
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define sv (as <stretchy-vector> '(1 2)))
(define v (vector 1 2))
(define-method current-element ((c <stretchy-vector>) s) 'mine-sv)
(define-method next-state ((c <simple-object-vector>) s) 'mine-v)
(print (current-element sv 0))
(print (next-state v 0))
(define-method current-element ((c <stretchy-vector>) (s <integer>)) (list 'e (next-method)))
(print (try (method () (current-element sv 0))))
(print (map identity sv))
(print (as <list> sv))
(print (member? 2 sv))
(print (last sv))
(print (reduce1 + sv))
(define-method initial-state ((c <table>)) #f)
(define t (make <table>))
(set! (element t 'a) 1)
(print (as <list> t))
(print (empty? t))
(print (key-sequence t))
(for-each ((x t)) () (print x))
(define-method initial-state ((c <deque>)) #f)
(define d (as <deque> (vector 1 2)))
(print (list (reduce + 0 d) (empty? d) (any? odd? d) (initial-state d)))
(define-method current-element ((c <range>) (s <integer>)) 'r)
(print (as <list> (range from: 1 size: 2)))
(define-method current-element ((c <array>) (s <integer>)) 'x)
(define a (make <array> dimensions: '(1 2) fill: 3))
(print (list (as <list> a) (current-element a 0)))
(define-class <my-sv> (<stretchy-vector>))
(define-method initial-state ((c <my-sv>)) #f)
(define m (make <my-sv>))
(add! m 1)
(print (list (size m) (as <list> m) (empty? m)))
(define-method initial-state ((c <deque>)) next-method)
(print (initial-state d))
(print (size (make <array> dimensions: (list 2 2))))"
  "1
1
(e mine-sv)
{<stretchy-vector> 1 2}
(1 2)
#t
2
3
(1)
#f
(a)
(3 #f #t #f)
(1 2)
((3 3) 3)
(1 () #t)
#f
4
")
 ;; A program's method on binary< replaces or adds to the library's as in
 ;; the other implementation: the library's is on two <real>s in both, and
 ;; takes an <extended-float> itself (Bugs10 B1).
 (library-binary-less-on-reals
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(p 1 (method () (list (binary< 1 2) (< 1.0l0 2) (< 2 1.5l0) (< 1/3 0.5l0) (< 1.5s0 1.5l0) (< 3 2 1) (max 1 2.5l0 2) (min 1/2 0.25l0))))
(p 2 (method () (< 'a 'b)))
(p 3 (method () (< \"abc\" \"abd\")))
(p 4 (method () (< #\\a #\\b)))
(p 5 (method () (sort (list 3 1.0l0 2.5 1/2))))
(define-class <my-real> (<object>))
(p 6 (method () (< (make <my-real>) 1)))
(define-method binary< ((a <number>) (b <number>)) 'mine-number)
(p 7 (method () (list (binary< 1 2) (binary< 1.0l0 2))))
(define-method binary< ((a <float>) (b <object>)) 'mine-float)
(p 8 (method () (list (binary< 1 2) (binary< 1.0l0 2) (binary< 1.0 2))))
(define-method binary< ((a <real>) (b <real>)) (list 'mine-real (next-method)))
(p 9 (method () (list (binary< 1 2) (binary< 2 1.0l0))))"
  "1: (#t #t #f #t #f #f 2.5l0 0.25l0)
2: \"ERR: no applicable method for binary<\"
3: #t
4: #t
5: (1/2 1.0l0 2.5 3)
6: \"ERR: no applicable method for binary<\"
7: (#t #t)
8: (#t mine-float mine-float)
9: ((mine-real mine-number) (mine-real mine-number))
")
 ;; A program's method on =hash replaces or adds to the library's as in the
 ;; other implementation: the library's are on <object>, <number>,
 ;; <character>, <collection>, <sequence>, <pair>, both string classes and
 ;; <range> in both, and take an <extended-float> on <number> (Bugs10 B1).
 (library-hash-classes
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method same? (a b) (= (=hash a) (=hash b)))
(define-method h (x) (if (instance? x <integer>) (if (> x 1000) 'int x) (if (instance? x <pair>) (map h x) x)))
(p 1 (method () (list (same? 1 1.0) (same? 1.5l0 1.5) (same? 3/2 1.5l0) (same? #\\a #\\a) (same? (list 1 2) (vector 1 2)) (same? \"ab\" (vector #\\a #\\b)) (same? (range from: 1 size: 2) (list 1 2)) (same? (as <unicode-string> \"ab\") \"ab\"))))
(define t (make <table>))
(set! (element t (list 1 2)) 'l)
(set! (element t 1.5l0) 'x)
(p 2 (method () (list (element t (vector 1 2)) (element t 3/2) (element t 1.5))))
(define-method =hash ((c <list>)) 7)
(define-method =hash ((c <float>)) 8)
(define-method =hash ((c <real>)) 9)
(define-method =hash ((c <string>)) 10)
(define-method =hash ((c <collection>)) (list 'coll (next-method)))
(p 3 (method () (map h (list (=hash (list 1 2)) (=hash 1.5l0) (=hash 1.5) (=hash 3) (=hash \"ab\") (=hash (as <unicode-string> \"ab\"))))))
(p 4 (method () (first (=hash (make <table>)))))
(define-method =hash ((c <character>)) 11)
(define-method =hash ((c <sequence>)) 12)
(p 5 (method () (map h (list (=hash #\\a) (=hash (vector 1)) (=hash (list 1)) (=hash \"a\") (=hash (range from: 1))))))
(define-method =hash ((c <pair>)) (list 'pair (next-method)))
(p 6 (method () (=hash (list 1))))
(define-method =hash ((c <range>)) (list 'range (instance? (next-method) <integer>)))
(p 7 (method () (list (=hash (range from: 1)) (=hash (range from: 1 size: 3)))))"
  "1: (#t #t #t #t #t #t #t #t)
2: (l x x)
3: (int 8 8 9 int int)
4: coll
5: (11 12 int int int)
6: (pair 7)
7: ((range #t) (range #t))
")
 ;; A program's method on as replaces or adds to the library's as in the
 ;; other implementation: the library's are on the classes the compiled
 ;; library's are on in both, one method converting a collection to any of
 ;; its sequence classes (Bugs10 B1).
 (library-as-classes
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(p 1 (method () (list (as <list> (vector 1 2)) (as <vector> '(1 2)) (as <integer> 2.0) (as <rational> 1.5) (as <float> 1/2) (as <real> 3))))
(define-method as ((c (singleton <list>)) x) (list 'mine-list x))
(define-method as ((c (singleton <vector>)) (x <sequence>)) (list 'mine-vector (next-method)))
(define-method as ((c (singleton <integer>)) x) (list 'mine-int x))
(define-method as ((c (singleton <float>)) (x <number>)) (list 'mine-float x))
(define-method as ((c (singleton <real>)) (x <real>)) 'mine-real)
(define-method as ((c (singleton <string>)) (x <collection>)) (list 'mine-string (next-method)))
(define-method as ((c <class>) (x <list>)) (list 'mine-class-list (next-method)))
(p 2 (method () (as <list> (vector 1 2))))
(p 3 (method () (as <vector> '(1 2))))
(p 4 (method () (as <vector> (range from: 1 size: 2))))
(p 5 (method () (list (as <integer> 3/2) (as <integer> 2.0) (as <integer> #\\a))))
(p 6 (method () (list (as <float> 1/2) (as <float> 1.5s0) (as <single-float> 1/2))))
(p 7 (method () (list (as <real> 3) (as <rational> 3))))
(p 8 (method () (as <string> (list #\\a))))
(p 9 (method () (as <list> (range from: 1))))
(p 10 (method () (as <stretchy-vector> (range from: 1))))
(p 11 (method () (as <deque> '(1 2))))
(p 12 (method () (as <table> '(a))))
(p 13 (method () (as <byte-string> 'abc)))"
  "1: ((1 2) #(1 2) 2 3/2 0.5 3)
2: (mine-list #(1 2))
3: (mine-vector (mine-class-list #(1 2)))
4: (mine-vector #(1 2))
5: ((mine-int 3/2) 2 97)
6: (0.5 1.5s0 0.5s0)
7: (mine-real 3)
8: (mine-string (mine-class-list \"a\"))
9: (mine-list {range 1 by 1})
10: \"ERR: as: the range is unbounded\"
11: (mine-class-list {<deque> 1 2})
12: {table 0 => a}
13: \"abc\"
")
 ;; A program's method on print-object replaces or adds to the library's
 ;; as in the other implementation: the library's are on the classes the
 ;; compiled library's are on in both, and their next-method prints alike.
 ;; A program's sequence is empty if its initial-state is #f (Bugs10 B1,
 ;; B6).
 (library-print-object-classes
  "(define-class <ps> (<sequence>))
(define-method initial-state ((c <ps>)) #f)
(define-method size ((c <ps>)) 2)
(define-class <my-sv> (<stretchy-vector>))
(define s (make <my-sv>))
(add! s 1)
(define-method size ((c <my-sv>)) 0)
(print (list (make <ps>) s))
(define-method print-object ((c <pair>) s e) (format s \"P[\") (next-method) (format s \"]\"))
(define-method print-object ((c <symbol>) s e) (format s \"S[\") (next-method) (format s \"]\"))
(define-method print-object ((c <string>) s e) (format s \"STR[\") (next-method) (format s \"]\"))
(define-method print-object ((c <range>) s e) (format s \"R[\") (next-method) (format s \"]\"))
(define-method print-object ((c <sequence>) s e) (format s \"SEQ[\") (next-method) (format s \"]\"))
(print (list 'a \"b\" (range from: 1 size: 2) (as <stretchy-vector> '(1)) #\\c))
(define-method print-object ((c <vector>) s e) (format s \"MINE-VEC\"))
(define-method print-object ((c <list>) s e) (format s \"MINE-LIST\"))
(define-method print-object ((c <real>) s e) (format s \"MINE-REAL\"))
(define-method print-object ((c <collection>) s e) (format s \"MINE-COLL\"))
(format #t \"~a ~a ~a ~a~%\" (vector 1 2) (list 1 2) 3 (make <table>))"
  "({<ps>} {<my-sv> 1})
P[SEQ[{instance of <pair>}]]
#(MINE-REAL MINE-REAL) P[MINE-LIST] MINE-REAL {table}
")
 ;; A program's subclass of <string> prints as a string on any stream, its
 ;; characters by its iteration protocol, and one holding a non-character
 ;; is the same error in both (Bugs10 B5).
 (program-string-prints-as-a-string
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-class <my-string> (<string>) (chars init-keyword: chars:))
(define-method size ((s <my-string>)) (size (chars s)))
(define-method element ((s <my-string>) i #key default) (element (chars s) i))
(define-method initial-state ((s <my-string>)) (if (> (size (chars s)) 0) 0 #f))
(define-method next-state ((s <my-string>) i) (if (< (+ i 1) (size (chars s))) (+ i 1) #f))
(define-method current-element ((s <my-string>) i) (element (chars s) i))
(define ms (make <my-string> chars: \"a\\\"b\"))
(format #t \"~s~%\" (format #f \"~a ~s\" ms ms))
(print ms)
(format #t \"~a~%\" ms)
(display ms)
(newline)
(define bad (make <my-string> chars: (vector #\\a 1)))
(p 1 (method () (format #f \"~a\" bad)))
(p 2 (method () (format #f \"~s\" bad)))
(p 3 (method () (display bad)))
(p 4 (method () (print bad)))"
  "\"a\\\"b \\\"a\\\\\\\"b\\\"\"
\"a\\\"b\"
a\"b
a\"b
1: \"ERR: a string holds only characters: 1\"
2: \"ERR: a string holds only characters: 1\"
a3: \"ERR: a string holds only characters: 1\"
\"a4: \"ERR: a string holds only characters: 1\"
")
 ;; map-into by keys reads the library's own list of keys by its pairs, not
 ;; by a program's methods on <pair> (Bugs10 L3).
 (map-into-by-keys-reads-its-own-keys
  "(define t (make <table>))
(set! (element t 0) 'x)
(set! (element t 1) 'y)
(define t2 (make <table>))
(set! (element t2 1) 'b)
(set! (element t2 2) 'c)
(format #t \"~s~%\" (map-into (make <table>) list t t2))
(format #t \"~s~%\" (map-into (make <table>) list (vector 'p 'q 'r) t2))
(format #t \"~s~%\" (map-into (vector 0 0 0) list t2 (vector 'p 'q 'r)))
(define calls 0)
(define-method initial-state ((c <pair>)) (set! calls (+ calls 1)) #f)
(format #t \"~s~%\" (map-into (vector 0 0) identity t))
(format #t \"~s~%\" (map-into (make <table>) identity t))
(format #t \"~s~%\" calls)
(define-method current-element ((c <pair>) s) (if (integer? (head s)) (* 10 (head s)) (head s)))
(format #t \"~s~%\" (map-into (vector 0 0) identity t))
(format #t \"~s~%\" (map-into (make <table>) identity t))"
  "{table 1 => (y b)}
{table 1 => (q b) 2 => (r c)}
#(0 (b q) (c r))
#(x y)
{table 0 => x 1 => y}
0
#(x y)
{table 0 => x 1 => y}
")
 ;; remove-duplicates! of a stretchy vector or a deque works in place, its
 ;; elements as its iteration gives them, not by a program's remove-duplicates
 ;; (Bugs10 L4).
 (remove-duplicates-in-place-is-the-librarys
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method remove-duplicates ((s <simple-object-vector>) #key test) 'mine)
(define-method remove-duplicates ((s <deque>) #key test) 'mine)
(p 1 (method () (remove-duplicates! (as <stretchy-vector> '(1 1 2)))))
(p 2 (method () (remove-duplicates! (as <deque> '(1 1 2)))))
(p 3 (method () (remove-duplicates! (as <deque> '(1 2 1 3 2)) test: (method (a b) (format #t \"[~a ~a]\" a b) (= a b)))))
(define calls 0)
(define-class <msv> (<stretchy-vector>))
(define-method current-element ((c <msv>) s) (set! calls (+ calls 1)) (next-method))
(define-class <md> (<deque>))
(define-method current-element ((c <md>) s) (set! calls (+ calls 1)) (next-method))
(define made 0)
(define-method initialize ((d <md>) #rest r) (set! made (+ made 1)) (next-method))
(define v (make <msv>))
(define v-filled (begin (add! v 1) (add! v 1) (add! v 2) #t))
(p 4 (method () (remove-duplicates! v)))
(p 5 (method () calls))
(define d (make <md>))
(define d-filled (begin (push-last d 1) (push-last d 1) (push-last d 2) #t))
(set! calls 0)
(p 6 (method () (remove-duplicates! d)))
(p 7 (method () (list calls made)))"
  "1: {<stretchy-vector> 1 2}
2: {<deque> 1 2}
[1 2][2 1][1 1][2 3][1 3][3 2][2 2]3: {<deque> 1 2 3}
4: {<msv> 1 2}
5: 5
6: {<md> 1 2}
7: (5 1)
")
 ;; The library's add-new, add!, remove!, remove-duplicates! and sort! of its
 ;; own sequences use its own add, add!, remove, remove-duplicates and sort,
 ;; not a program's methods; of a program's sequence, the generic functions
 ;; (Bugs10 B3).
 (library-bang-functions-use-their-own
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method remove ((s <simple-object-vector>) v #key test count) 'mine)
(define-method remove ((s <byte-string>) v #key test count) 'mine)
(define-method remove ((s <range>) v #key test count) 'mine)
(define-method remove-duplicates ((s <pair>) #key test) 'mine)
(define-method remove-duplicates ((s <simple-object-vector>) #key test) 'mine)
(define-method remove-duplicates ((s <range>) #key test) 'mine)
(define-method add ((s <pair>) x) 'mine)
(define-method add ((s <simple-object-vector>) x) 'mine)
(define-method add ((s <deque>) x) 'mine)
(define-method add ((s <range>) x) 'mine)
(define-method add ((s <stretchy-vector>) x) 'mine)
(define-method add! ((s <simple-object-vector>) x) 'mine)
(define-method add! ((s <pair>) x) 'mine)
(define-method sort ((s <range>) #key test stable) 'mine)
(p 1 (method () (remove! (vector 1 2 1) 1)))
(p 2 (method () (remove! \"abca\" #\\a)))
(p 3 (method () (remove! (range from: 1 size: 3) 2)))
(p 4 (method () (remove-duplicates! (list 1 1 2))))
(p 5 (method () (remove-duplicates! (vector 1 1 2))))
(p 6 (method () (remove-duplicates! (range from: 1 size: 3))))
(p 7 (method () (add-new (list 1 2) 3)))
(p 8 (method () (add-new (vector 1 2) 3)))
(p 9 (method () (add-new (as <deque> '(1 2)) 3)))
(p 10 (method () (add-new (range from: 1 size: 2) 3)))
(p 11 (method () (add-new (as <stretchy-vector> '(1 2)) 3)))
(p 12 (method () (add-new! (vector 1 2) 3)))
(p 13 (method () (add-new! (list 1 2) 3)))
(p 14 (method () (add! (vector 1 2) 3)))
(p 15 (method () (add! (range from: 1 size: 2) 3)))
(p 16 (method () (sort! (range from: 3 by: -1 size: 3))))
(p 17 (method () (add-new (range from: 1) 0)))
(p 18 (method () (add-new (range from: 1) 2)))
(p 19 (method () (add! (range from: 1) 2)))
(define-class <myseq> (<mutable-sequence>) (l init-value: '()))
(define-method initial-state ((s <myseq>)) (if (empty? (l s)) #f (l s)))
(define-method next-state ((s <myseq>) st) (if (empty? (tail st)) #f (tail st)))
(define-method current-element ((s <myseq>) st) (head st))
(define-method add ((s <myseq>) x) 'myseq-add)
(define-method remove ((s <myseq>) x #key test count) 'myseq-remove)
(p 20 (method () (add-new (make <myseq>) 1)))
(p 21 (method () (add! (make <myseq>) 1)))
(p 22 (method () (remove! (make <myseq>) 1)))"
  "1: #(2)
2: \"bc\"
3: (1 3)
4: (1 2)
5: #(1 2)
6: (1 2 3)
7: (3 1 2)
8: #(3 1 2)
9: {<deque> 3 1 2}
10: (3 1 2)
11: {<stretchy-vector> 1 2 3}
12: #(3 1 2)
13: (3 1 2)
14: mine
15: (3 1 2)
16: (1 2 3)
17: \"ERR: add: the range is unbounded\"
18: {range 1 by 1}
19: \"ERR: add!: the range is unbounded\"
20: myseq-add
21: myseq-add
22: myseq-remove
")
 ;; With a program's methods on characters' case, the library still converts
 ;; its own strings a character at a time, not by a program's map or map-into
 ;; (Bugs10 L6).
 (string-case-converts-its-own-characters
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method as-lowercase ((c <character>)) (if (= c #\\Q) 1 #\\x))
(define-method as-uppercase ((c <character>)) (if (= c #\\q) #\\Ā #\\Y))
(define-method map ((f <function>) (s <byte-string>) #rest r) \"mine\")
(define-method map-into ((s <byte-string>) (f <function>) c #rest r) \"mine2\")
(define-method map ((f <function>) (s <unicode-string>) #rest r) \"mine\")
(define-method map-into ((s <unicode-string>) (f <function>) c #rest r) \"mine2\")
(p 1 (method () (as-lowercase \"ABC\")))
(p 2 (method () (as-uppercase \"abc\")))
(p 3 (method () (as-lowercase! (copy-sequence \"ABC\"))))
(p 4 (method () (as-uppercase! (copy-sequence \"abc\"))))
(define u (as <unicode-string> \"abĀ\"))
(p 5 (method () (as-lowercase u)))
(p 6 (method () (list (as-uppercase u) (object-class (as-uppercase u)) (object-class (as-lowercase u)))))
(p 7 (method () (as-uppercase! u)))
(p 8 (method () (as-lowercase \"AQB\")))
(p 9 (method () (as-uppercase \"aqb\")))
(p 10 (method () (as-uppercase u)))
(define b (copy-sequence \"aqb\"))
(p 11 (method () (as-uppercase! b)))
(p 12 (method () b))
(p 13 (method () (as-lowercase \"\")))
(p 14 (method () (as-lowercase (as <unicode-string> \"QĀ\"))))
(p 15 (method () (as-lowercase! (as <unicode-string> \"QĀ\"))))"
  "1: \"xxx\"
2: \"YYY\"
3: \"xxx\"
4: \"YYY\"
5: \"xxx\"
6: (\"YYY\" {the class <unicode-string>} {the class <unicode-string>})
7: \"YYY\"
8: \"ERR: a <byte-string> holds only 8-bit characters: 1\"
9: \"ERR: a <byte-string> holds only 8-bit characters: #\\\\Ā\"
10: \"YYY\"
11: \"ERR: a <byte-string> holds only 8-bit characters: #\\\\Ā\"
12: \"Yqb\"
13: \"\"
14: \"ERR: a string holds only characters: 1\"
15: \"ERR: a string holds only characters: 1\"
")
 ;; fill! of a table, and (setter current-element), store at the entry the
 ;; state is at, not by looking the key up again with a program's binary=
 ;; (Bugs10 L8).
 (table-fill-stores-at-its-entries
  "(define t (make <table>))
(set! (element t 0) 'x)
(set! (element t 1) 'y)
(define t2 (shallow-copy t))
(define-method binary= ((a <integer>) (b <integer>)) #f)
(print (fill! t 0))
(print (size t))
(print (fill! t2 7 start: 1))
(print (map-into t2 (method (x) 9) (vector 1 2)))
(for-each ((e t)) () (print e))
(print (begin (for ((s (initial-state t2) (next-state t2 s))) ((not s)) (set! (current-element t2 s) 'z)) t2))"
  "{table 0 => 0 1 => 0}
2
{table 0 => 7 1 => 7}
{table 0 => 9 0 => 7 1 => 9 1 => 7}
0
0
{table 0 => z 0 => z 1 => z 1 => z}
")
 ;; A program's = passed as test: is the program's own, even inlined into the
 ;; library's code, so its binary= methods decide (Bugs10 C6).
 (test-equal-is-the-programs
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method binary= ((a <integer>) (b <integer>)) #f)
(define v (vector 1 2))
(define-method f (w) (member? 2 w test: =))
(p 1 (method () (member? 2 (vector 1 2) test: =)))
(p 2 (method () (member? 2 v test: =)))
(p 3 (method () (remove (vector 1 2) 2 test: =)))
(p 4 (method () (add-new (vector 1 2) 2 test: =)))
(p 5 (method () (remove-duplicates (vector 1 1) test: =)))
(p 6 (method () (f (vector 1 2))))
(p 7 (method () (find-key (vector 1 2) (curry = 2))))
(p 8 (method () (sort (vector 3 1 2) test: <)))
(p 9 (method () (member? 2 (list 1 2) test: =)))
(p 10 (method () (any? (method (x) (= x 2)) (vector 1 2))))
(p 11 (method () (dotimes (i 3 i) i)))
(p 12 (method () (= (vector 1 2) (vector 1 2))))"
  "1: #f
2: #f
3: #(1 2)
4: #(2 1 2)
5: #(1 1)
6: #f
7: #f
8: #(1 2 3)
9: #f
10: #f
11: 3
12: #f
")
 ;; Two ranges are compared as C's library compares them: sizes, bounds and
 ;; steps by =, which a program's binary= methods change (Bugs10 L7).
 (range-equal-by-the-programs-equal
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define r1 (range from: 0 size: 2))
(define r2 (range from: 0 size: 2))
(define u1 (range from: 0 by: 2))
(define u2 (range from: 0 by: 2))
(define f1 (copy-sequence (range from: 0.0 by: 0.1 size: 5) start: 1))
(define f2 (copy-sequence (range from: 0.0 by: 0.1 size: 5) start: 1))
(p 0 (method () (list (= r1 r2) (= u1 u2) (= f1 f2) (= r1 (range from: 0 size: 3)) (= (range from: 1 size: 0) (range from: 5 size: 0)))))
(define-method binary= ((a <integer>) (b <integer>)) #f)
(p 1 (method () (= r1 r2)))
(p 2 (method () (= (vector 0 1) (vector 0 1))))
(p 3 (method () (= u1 u2)))
(p 4 (method () (= f1 f2)))
(p 5 (method () (= (range from: 1 size: 0) (range from: 5 size: 0))))
(define t (make <table>))
(set! (element t r1) 'found)
(p 6 (method () (element t r2 default: 'default)))"
  "0: (#t #t #t #f #t)
1: #f
2: #f
3: #f
4: #f
5: #f
6: default
")
 ;; member? of a float range answers #f, not a float overflow, for a value
 ;; far from it (Bugs10 B11).
 (float-range-member-far-away
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(p 1 (method () (member? 1e300 (range from: 0.0 by: 1e-300 size: 2))))
(p 2 (method () (member? -1e308 (range from: 1e308 by: -1.0 size: 2))))
(p 3 (method () (member? 1e308 (range from: -1e308 by: 1.0))))
(p 4 (method () (member? 0.30000000000000004 (range from: 0.0 by: 0.1 size: 5))))
(p 5 (method () (member? 0.3 (range from: 0.0 by: 0.1 size: 5))))
(p 6 (method () (member? 5e-324 (range from: 0.0 by: 5e-324 size: 3))))
(p 7 (method () (member? 1.0e19 (range from: 0.0 by: 1.0))))
(p 8 (method () (member? 4.0 (range from: 0.0 by: 1.0) test: =)))
(p 9 (method () (member? 4 (range from: 0.0 by: 1.0 size: 9) test: =)))
(p 10 (method () (member? 1e307 (range from: 0.0 by: 1e290 size: 3))))
(p 11 (method () (member? 1.7976931348623157e308 (range from: -1.0 by: 1e300 size: 3))))
(p 12 (method () (member? -1e300 (copy-sequence (range from: 0.0 by: 0.1 size: 5) start: 1))))"
  "1: #f
2: #f
3: #f
4: #t
5: #f
6: #t
7: #f
8: #t
9: #t
10: #f
11: #f
12: #f
")
 ;; handler-bind refuses an instance of a program's subclass of <method>, which
 ;; is no function, when it is evaluated (Bugs10 L13).
 (handler-bind-takes-only-functions
  "(define-class <mym> (<method>))
(print (handler-case (handler-bind (<error> (make <mym>)) 'no-signal) ((<error> condition: c) (list 'caught c))))
(print (handler-case (handler-bind (<error> (make <mym>)) (error \"x\")) ((<error> condition: c) (list 'caught c))))
(print (handler-case (handler-bind (<error> (method (c) 'h) test: (make <mym>)) 'no-signal) ((<error> condition: c) (list 'caught c))))
(print (handler-bind (<warning> (method (c next) (print (quote handled)) (quote h))) (signal \"w\") 'done))
(define-generic-function g (c next))
(define-method g (c next) (quote gh))
(print (handler-bind (<warning> g) (signal \"w\") 'done2))
(print 'end)"
  "(caught handler-bind: not a function: {instance of <mym>})
(caught handler-bind: not a function: {instance of <mym>})
(caught handler-bind: the test: is not a function: {instance of <mym>})
handled
done
done2
end
")
 ;; A backquote's dotted tail is walked whole: a vector in it is filled in,
 ;; and a backquote or an unquote there is at its own depth (Bugs10 L11).
 (backquote-dotted-tail-walked
  "(define x 5)
(define l '(7 8))
(format #t \"~s~%\" `(1 . #(2 ,x)))
(format #t \"~s~%\" `(1 2 . #(,x ,@l 3)))
(format #t \"~s~%\" `(1 . ,x))
(format #t \"~s~%\" `(1 . #(2 3)))
(format #t \"~s~%\" `(1 . 2))
(format #t \"~s~%\" `#(1 (2 . #(,x))))
(format #t \"~s~%\" `(1 . `#(2 ,,x)))
(format #t \"~s~%\" `(1 . `(2 . ,,x)))
(format #t \"~s~%\" `(1 . `(2 ,,x . ,x)))
(format #t \"~s~%\" ``(1 . ,(a . ,x)))
(format #t \"~s~%\" `(a b . (quasiquote c)))"
  "(1 . #(2 5))
(1 2 . #(5 7 8 3))
(1 . 5)
(1 . #(2 3))
(1 . 2)
#(1 (2 . #(5)))
(1 quasiquote #(2 (unquote 5)))
(1 quasiquote (2 unquote 5))
(1 quasiquote (2 (unquote 5) unquote x))
(quasiquote (1 unquote (a . 5)))
(a b quasiquote c)
")
 ;; make of a 2-D array's class-for-copy makes an array as make of <array>
 ;; does: never one whose slots are unset (Bugs10 B8).
 (array-class-for-copy-makes-arrays
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define a (make <array> dimensions: '(2 2)))
(define k (class-for-copy a))
(p 0 (method () k))
(p 01 (method () (object-class a)))
(p 02 (method () (instance? a k)))
(p 1 (method () (format #f \"~a\" (make k))))
(p 2 (method () (size (make k))))
(p 3 (method () (dimensions (make k))))
(p 4 (method () (make k dimensions: '(1 2))))
(p 5 (method () (shallow-copy a)))
(p 6 (method () (map (method (x) 1) a)))
(p 7 (method () (class-for-copy (make <array> dimensions: '(3)))))
(p 8 (method () (make <array> dimensions: '(1 2))))
(define g (make k dimensions: '(3) fill: 'z))
(p 9 (method () g))
(p 10 (method () (list (size g) (dimensions g) (aref g 2) (element g '(1)) (instance? g k) (instance? g <vector>))))
(p 11 (method () (begin (set! (aref g 0) 'a) g)))
(p 12 (method () (shallow-copy g)))
(p 13 (method () (make k dimensions: '())))
(p 14 (method () (make k dimensions: '(2 0 3))))
(p 15 (method () (make k dimensions: 5)))
(p 16 (method () (map (method (x) (list x)) g)))
(p 17 (method () (= g (vector 'a 'z 'z))))
(p 18 (method () (aref g 1 1)))
(p 19 (method () (make k dimensions: '(2 2) size: 3)))"
  "0: {the class <%general-array>}
1: {the class <%general-array>}
2: #t
1: \"ERR: make: <array> requires dimensions:\"
2: \"ERR: make: <array> requires dimensions:\"
3: \"ERR: make: <array> requires dimensions:\"
4: {<array> #f #f}
5: {<array> #f #f #f #f}
6: {<array> 1 1 1 1}
7: {the class <simple-object-vector>}
8: {<array> #f #f}
9: #(z z z)
10: \"ERR: element: there is no element at the index (1)\"
11: #(a z z)
12: #(a z z)
13: {<array> #f}
14: {<array>}
15: \"ERR: make: the dimensions of an <array> are not non-negative integers: 5\"
16: #((a) (z) (z))
17: #t
18: \"ERR: aref: the wrong number of indices for #(a z z)\"
19: {<array> #f #f #f #f}
")
 ;; A program's subclass of <string> is a string to format, error, signal,
 ;; as <symbol>, as <keyword> and the case conversions in both (Bugs10 B4).
 (program-string-is-a-string
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-class <my-string> (<string>) (chars init-keyword: chars:))
(define-method size ((s <my-string>)) (size (chars s)))
(define-method element ((s <my-string>) i #key default) (element (chars s) i))
(define-method initial-state ((s <my-string>)) (if (> (size (chars s)) 0) 0 #f))
(define-method next-state ((s <my-string>) i) (if (< (+ i 1) (size (chars s))) (+ i 1) #f))
(define-method current-element ((s <my-string>) i) (element (chars s) i))
(define ms (make <my-string> chars: \"x=~a\"))
(p 1 (method () (format #f ms 5)))
(p 2 (method () (error ms 7)))
(p 3 (method () (handler-case (signal ms 8) ((<warning> condition: w) (format #f \"~a\" w)))))
(p 4 (method () (as <symbol> ms)))
(p 5 (method () (as <keyword> ms)))
(p 6 (method () (as-uppercase ms)))
(p 7 (method () (as-lowercase! ms)))
(p 8 (method () (condition-format-string (make <simple-error> format-string: ms format-arguments: '(1)))))
(p 9 (method () (format #f \"~a\" (make <simple-error> format-string: ms format-arguments: '(1)))))
(p 10 (method () (format #f (make <my-string> chars: \"~s and ~a~%\") \"s\" 'a)))
(p 11 (method () (format #f 5)))
(p 12 (method () (error 5)))
(p 13 (method () (as <symbol> (make <my-string> chars: \"Hello\"))))
(p 14 (method () (handler-case (signal ms 9) ((<simple-warning> condition: w) (condition-format-arguments w)))))"
  "1: \"x=5\"
2: \"ERR: x=7\"
3: \"x=8\"
4: x=~a
5: x=~a:
6: \"ERR: keyword argument not accepted: size:\"
7: \"ERR: no applicable method for (setter current-element)\"
8: \"x=~a\"
9: \"x=1\"
10: \"\\\"s\\\" and a
\"
11: \"ERR: format: not a string: 5\"
12: \"ERR: error: not a condition or a string: 5\"
13: Hello
14: (9)
")
 ;; A program's subclass of <character> is not a character to make <string>
 ;; and as <string>, which say so as C does (Bugs10 L14).
 (program-character-is-not-a-character
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-class <mychar> (<character>))
(define c (make <mychar>))
(p 1 (method () (make <string> size: 2 fill: c)))
(p 2 (method () (make <byte-string> size: 2 fill: c)))
(p 3 (method () (make <unicode-string> size: 2 fill: c)))
(p 4 (method () (make <string> size: 2 fill: 5)))
(p 5 (method () (make <unicode-string> size: 2 fill: 5)))
(p 6 (method () (make <byte-string> size: 2 fill: (as <character> 300))))
(p 7 (method () (set! (element (make <string> size: 2) 0) c)))
(p 8 (method () (set! (element (make <string> size: 2) 0) 5)))
(p 9 (method () (set! (element (make <unicode-string> size: 2) 0) c)))
(p 10 (method () (fill! (make <string> size: 2) c)))
(p 11 (method () (as-uppercase c)))
(p 12 (method () (as <string> (list #\\a c))))
(p 13 (method () (map-as <string> identity (vector c))))
(p 14 (method () (concatenate \"ab\" (list c))))
(p 15 (method () (format #f \"~a\" (vector c))))
(p 16 (method () (as <string> (list #\\a 5))))"
  "1: \"ERR: not a character: {instance of <mychar>}\"
2: \"ERR: make: a <byte-string> holds only 8-bit characters: {instance of <mychar>}\"
3: \"ERR: make: fill: must be a character: {instance of <mychar>}\"
4: \"ERR: make: a <byte-string> holds only 8-bit characters: 5\"
5: \"ERR: make: fill: must be a character: 5\"
6: \"ERR: make: a <byte-string> holds only 8-bit characters: #\\\\Ĭ\"
7: \"ERR: a <byte-string> holds only 8-bit characters: {instance of <mychar>}\"
8: \"ERR: a <byte-string> holds only 8-bit characters: 5\"
9: \"ERR: a string holds only characters: {instance of <mychar>}\"
10: \"ERR: a <byte-string> holds only 8-bit characters: {instance of <mychar>}\"
11: \"ERR: not a character: {instance of <mychar>}\"
12: \"ERR: not a character: {instance of <mychar>}\"
13: \"ERR: not a character: {instance of <mychar>}\"
14: \"ERR: a <byte-string> holds only 8-bit characters: {instance of <mychar>}\"
15: \"#({instance of <mychar>})\"
16: \"ERR: a <byte-string> holds only 8-bit characters: 5\"
")
 ;; element's error for a float index names the key the program passed, in
 ;; both (Bugs10 B12).
 (element-error-names-the-key-given
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(p 1 (method () (element (list 6) 1.0)))
(p 2 (method () (element \"6\" 2.0s0)))
(p 3 (method () (element (vector) -0.0)))
(p 4 (method () (element (range from: 6 size: 1) 1.0l0)))
(p 5 (method () (element (as <stretchy-vector> '(1)) 3.0)))
(p 6 (method () (element (as <deque> '(1)) 3.0)))
(p 7 (method () (element (as <unicode-string> \"ab\") 5.0)))
(p 8 (method () (element (list 6) 0.0)))
(p 9 (method () (element (list 6) 1.0 default: 'd)))
(p 10 (method () (element (list 6) 0.5)))
(p 11 (method () (element (vector 1 2) 1.0d0)))
(p 12 (method () (element (list 6) -1.0)))
(p 13 (method () (element (list 6) 5)))
(p 14 (method () (element (make <array> dimensions: '(2)) 7.0)))"
  "1: \"ERR: element: there is no element at the index 1.0\"
2: \"ERR: element: there is no element at the index 2.0s0\"
3: \"ERR: element: there is no element at the index -0.0\"
4: \"ERR: element: there is no element at the index 1.0l0\"
5: \"ERR: element: there is no element at the index 3.0\"
6: \"ERR: element: there is no element at the index 3.0\"
7: \"ERR: element: there is no element at the index 5.0\"
8: 6
9: d
10: \"ERR: element: there is no element at the index 0.5\"
11: 2
12: \"ERR: element: there is no element at the index -1.0\"
13: \"ERR: element: there is no element at the index 5\"
14: \"ERR: element: there is no element at the index 7.0\"
")
 ;; dimensions of a program's subclass of <stretchy-vector> is its size, by
 ;; the generic size, in both (Bugs10 B7).
 (dimensions-of-program-stretchy-vector
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-class <my-sv> (<stretchy-vector>))
(define s (make <my-sv>))
(add! s 1) (add! s 2)
(p 0 (method () (list (dimensions s) (size s))))
(define-method size ((c <my-sv>)) 99)
(p 1 (method () (dimensions s)))
(p 4 (method () (dimensions (as <stretchy-vector> '(1 2 3)))))
(define-class <my-a> (<array>))
(define-method size ((c <my-a>)) 5)
(p 5 (method () (dimensions (make <my-a>))))"
  "0: ((2) 2)
1: (99)
4: (3)
5: (5)
")
 ;; The library counts with its own comparison and arithmetic for all its
 ;; numbers, a non-integer count: or skip: too, whatever binary< and binary-
 ;; methods the program adds, in both (Bugs10 B9).
 (library-counts-with-its-own-arithmetic
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method binary< ((a <integer>) (b <float>)) #f)
(p 1 (method () (remove (list 1 2 1 1) 1 count: 1.5)))
(p 2 (method () (find-key (list 1 2 1 1) odd? skip: 0.5)))
(p 3 (method () (replace-elements! (list 1 2 1 1) odd? (method (x) 0) count: 2.5)))
(p 4 (method () (remove! (as <stretchy-vector> '(1 2 1 1)) 1 count: 1.5)))
(p 5 (method () (dotimes (i 2.5 i) i)))
(p 6 (method () (< 1 2.5)))
(p 7 (method () (remove (list 1 2 1 1) 1 count: 1/2)))
(p 8 (method () (dotimes (i 5/2 i) i)))
(define-method binary- ((a <float>) (b <integer>)) 0.0)
(p 9 (method () (remove (list 1 2 1 1) 1 count: 2.5)))
(p 10 (method () (- 2.5 1)))"
  "1: (2 1)
2: 2
3: (0 2 0 0)
4: {<stretchy-vector> 2 1}
5: 3
6: #f
7: (2 1 1)
8: 3
9: (2)
10: 0.0
")
 ;; A refused define-method or slot accessor leaves no new generic function
 ;; behind: the method's specializers are made first, and a slot's setter
 ;; is checked before its getter is defined, in both (Bugs10 B14).
 (refused-definition-changes-nothing
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(p 1 (method () (define-method f ((x <later>)) 'b)))
(p 2 (method () f))
(define-class <later> (<object>))
(define v 7)
(define-class <q> (<object>))
(p 3 (method () (define-slot <q> extra setter: v)))
(p 4 (method () extra))
(p 5 (method () (define-class <r> (<object>) (v init-value: 1))))
(p 6 (method () (setter v)))"
  "1: \"ERR: the variable <later>@dylan-user has no value\"
2: \"ERR: the variable f@dylan-user has no value\"
3: \"ERR: v is defined both as a variable and as a generic function\"
4: \"ERR: the variable extra@dylan-user has no value\"
5: \"ERR: v is defined both as a variable and as a generic function\"
6: \"ERR: the variable (setter v)@dylan-user has no value\"
")
 ;; The elements, members and intersections of ranges of rationals are
 ;; exact, however far beyond 63 bits the work goes, when the answer fits
 ;; (Bugs10 C5).
 (range-rational-work-beyond-63-bits
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(p 1 (method () (element (range from: -1000000000000000000 by: 4611686018427387903/5 size: 3) 2)))
(p 2 (method () (element (range from: -0.25 by: 4611686018427387903/5 size: 3) 2)))
(p 3 (method () (element (range from: 0.5s0 by: 1/3 size: 4) 3)))
(p 4 (method () (element (range from: 0.5 by: 3000000000000000000 size: 4) 3)))
(p 5 (method () (element (range from: 4611686018427387903 by: -1/2 size: 3) 2)))
(p 6 (method () (member? 3000000000000000000 (range from: 1/2 size: 3))))
(p 7 (method () (member? 4611686018427387903 (range from: -4611686018427387904 by: 1/2))))
(p 8 (method () (member? 4611686018427387903 (range from: -4611686018427387904 by: 1/2 size: 5))))
(p 9 (method () (member? 3/2 (range from: 1/2 by: 1/3 size: 5))))
(p 10 (method () (intersection (range from: 1 by: 1/2 size: 3) (range from: -3000000000000000000/11 by: 3 size: 5))))
(p 11 (method () (intersection (range by: 28/43 through: -42447491275990/43 from: -987150959910) (range from: -3187213481943714430 by: 1/7 size: 4))))
(p 12 (method () (intersection (range through: 500000000000000000 from: -4611686018427387904/999999937 up-to: -3 by: 300000000000000000) (range from: -4 by: 150000000000000000 size: 5))))
(p 13 (method () (intersection (range from: -982832973080 size: 0 by: -100000000000000000/7) (range from: -200006879830811560/7 by: -1/1000000 size: 0))))
(p 14 (method () (intersection (range from: 1/2 by: 1/3 size: 30) (range from: 1/6 by: 1/2 size: 30))))
(p 15 (method () (intersection (range from: 1/2 by: -1/3) (range from: 3 by: -1/2))))
(p 16 (method () (intersection (range from: 1/2 by: 1/3) (range from: 3 by: -1/2))))
(p 17 (method () (intersection (range from: 3 by: 2 size: 10) (range from: 9 by: -3 size: 10))))
(p 18 (method () (range from: 1/2 by: 1/1000000000000 up-to: 1000000000000000000/3 through: -5)))
(p 19 (method () (range from: 0.5 by: 1e-12 up-to: 1e18 through: -5.0)))"
  "1: 4223372036854775806/5
2: 1.8446744073709553e18
3: 1.5s0
4: 9.0e18
5: 4611686018427387902
6: #f
7: #t
8: #f
9: #t
10: {range 0 by 1 size 0}
11: {range 0 by 1 size 0}
12: {range 0 by 1 size 0}
13: {range 0 by 1 size 0}
14: {range 7/6 by 1 size 10}
15: {range 1/2 by -1}
16: {range 1/2 by 1 size 3}
17: {range 3 by 6 size 2}
18: {range 1/2 by 1/1000000000000 size 0}
19: {range 0.5 by 1.0e-12 size 0}
")
 ;; The library's methods of the numeric functions, the case conversions,
 ;; make, shallow-copy, function-arguments and remove-duplicates! are on
 ;; the same classes in both, so a program's methods on <number>, <float>,
 ;; <string>, <stream> and the rest dispatch alike, an <extended-float>
 ;; included; a program's make method on an abstract class cannot make one
 ;; by next-method (Bugs10 B19).
 (library-methods-on-the-same-classes
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method abs ((x <number>)) 'mine-abs)
(p 1 (method () (abs -1)))
(define-method integral? ((x <number>)) 'mine-integral)
(p 3 (method () (integral? 2)))
(define-method as-lowercase ((s <string>)) 'mine-lower)
(p 4 (method () (as-lowercase \"AB\")))
(define-method numerator ((x <real>)) 'mine-num)
(p 5 (method () (numerator 1/2)))
(define-method shallow-copy ((s <stream>)) 'mine-copy)
(p 6 (method () (shallow-copy (make <string-stream>))))
(p 7 (method () (shallow-copy *standard-output*)))
(define x (as <extended-float> -2.5))
(p 101 (method () (list (abs x) (+ x 1) (* x x) (/ x 2) (- x) (sqrt (abs x)) (floor x) (round/ x 2))))
(p 102 (method () (list (= x -2.5) (< x 0) (integral? x) (numerator x) (denominator x) (zero? x) (negative? x))))
(p 103 (method () (list (sin x) (atan2 x 1) (expt x 2) (exp x) (truncate/ 7 x) (modulo x 2) (rationalize x))))
(p 104 (method () (sqrt x)))
(p 105 (method () (log x)))
(p 106 (method () (list (object-class (abs x)) (object-class (+ 1 x)) (object-class (floor/ x 2)))))
(define-method abs ((y <float>)) (list 'mine-float (next-method)))
(p 107 (method () (abs x)))
(define-method binary+ ((a <float>) (b <integer>)) (list 'mine-plus (next-method)))
(p 108 (method () (+ x 1)))
(p 109 (method () (+ 1.5 1)))
(define-method numerator ((y <float>)) (list 'mine-num (next-method)))
(p 110 (method () (numerator x)))
(define-method make ((c (singleton <pair>)) #rest r) (list 'mine-pair (next-method)))
(p 111 (method () (make <pair>)))
(define-method make ((c (singleton <error>)) #rest r) (list 'mine-error (next-method)))
(p 112 (method () (make <error>)))
(define-method make ((c (singleton <string-stream>)) #rest r) (list 'mine-ss (next-method)))
(p 113 (method () (make <string-stream>)))
(define-method make ((c (singleton <stream>)) #rest r) (list 'mine-stream (next-method)))
(p 114 (method () (make <stream>)))
(p 115 (method () (bind ((a b c (function-arguments binary+))) (list a b c))))
(p 116 (method () (bind ((a b c (function-arguments (method (a #rest b #key c) a)))) (list a b c))))
(p 117 (method () (function-arguments 'x)))
(define-method function-arguments ((f <method>)) 'mine-fa)
(p 118 (method () (function-arguments (method (a) a))))
(p 119 (method () (bind ((a b c (function-arguments abs))) (list a b c))))
(p 120 (method () (remove-duplicates! (range from: 1 by: 0 size: 3))))
(define-method remove-duplicates! ((s <sequence>) #key test) 'mine-rd)
(p 121 (method () (remove-duplicates! (range from: 1 by: 0 size: 3))))
(p 122 (method () (list (as-lowercase \"AbC\") (as-uppercase! (copy-sequence \"xY\")) (as-uppercase (as <unicode-string> \"ab\")))))
(p 124 (method () (shallow-copy (make <string-stream>))))
(define-method shallow-copy ((s <string-stream>)) 'mine-ss-copy)
(p 125 (method () (shallow-copy (make <string-stream>))))
(p 126 (method () (as-uppercase (as <byte-string> (list (as <character> 255))))))"
  "1: 1
3: #t
4: mine-lower
5: 1
6: \"ERR: shallow-copy: cannot copy: {stream}\"
7: \"ERR: shallow-copy: cannot copy: {stream}\"
101: (2.5l0 -1.5l0 6.25l0 -1.25l0 2.5l0 1.5811388300841898l0 -3 -1)
102: (#t #t #f -5.0l0 2.0l0 #f #t)
103: (-0.5984721441039565l0 -1.1902899496825317l0 6.25l0 0.0820849986238988l0 -2 1.5l0 -5/2)
104: \"ERR: sqrt: the result would be complex: -2.5l0\"
105: \"ERR: log: the argument must be positive: -2.5l0\"
106: ({the class <extended-float>} {the class <extended-float>} {the class <integer>})
107: (mine-float 2.5l0)
108: (mine-plus -1.5l0)
109: (mine-plus 2.5)
110: (mine-num mine-num)
111: \"ERR: cannot make an instance of this class: {the class <pair>}\"
112: \"ERR: cannot make an instance of this class: {the class <error>}\"
113: (mine-ss {stream})
114: \"ERR: cannot make an instance of this class: {the class <stream>}\"
115: (2 #f #f)
116: (1 #t (c:))
117: \"ERR: function-arguments: not a function: x\"
118: mine-fa
119: (1 #f #f)
120: (1)
121: mine-rd
122: (mine-lower \"XY\" \"AB\")
124: (mine-ss {stream})
125: (mine-ss {stream})
126: \"ERR: a <byte-string> holds only 8-bit characters: #\\\\Ÿ\"
")
 ;; The intersection of an unbounded range of rationals with a range of
 ;; floats tries only the elements between the float range's bounds, found
 ;; exactly, a float bound taken as the rational it holds: a single-float
 ;; bound's rounding does not widen them to billions (Bugs10 B20)
 (range-intersection-exact-window
  "(define x (range by: 1/2 from: -3000000000000000000/11))
(format #t \"~s~%\" (intersection x (range by: -0.25s0 from: 0.5s0 size: 0)))
(format #t \"~s~%\" (intersection x (range by: -0.25 from: 0.5 size: 0)))
(format #t \"~s~%\" (intersection x (range by: 0.5s0 from: 0.5s0 size: 3) test: =))
(format #t \"~s~%\" (intersection (range by: 1/2 from: -300000000000000000) (range by: 0.5s0 from: 0.5s0 size: 3) test: =))
(format #t \"~s~%\" (intersection (range by: -1/2 from: 300000000000000000) (range by: 0.5s0 from: 0.5s0 size: 3) test: =))
(format #t \"~s~%\" (intersection (range by: 1/2 from: -300000000000000000) (range by: -0.5s0 from: 1.5s0 size: 3) test: =))
(format #t \"~s~%\" (intersection (range by: 1/1024 from: 0) (range by: 0.0009765625 from: 0.0 size: 5) test: =))
(format #t \"~s~%\" (intersection (range by: 1/3 from: 1/3) (range by: -1.0 from: 1.0 size: 2) test: =))
(format #t \"~s~%\" (intersection (range by: 3 from: 1) (range by: 1.0 from: 1.0e-30 size: 8) test: =))"
  "{range 0 by 1 size 0}
{range 0 by 1 size 0}
{range 0 by 1 size 0}
{range 1/2 by 1/2 size 3}
{range 3/2 by -1/2 size 3}
{range 1/2 by 1/2 size 3}
{range 0 by 1/1024 size 5}
{range 1 by 1/3 size 1}
{range 1 by 3 size 3}
")
 ;; The library walks the lists it makes for itself by their pairs, not by
 ;; a program's methods on the iteration protocol for lists (Bugs09 B1)
 (library-walks-its-own-lists
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method current-element ((c <list>) s) (list 'e (next-method)))
(define-method current-element ((c <pair>) s) (list 'e (next-method)))
(define v (vector 3 1 2 1))
(define sv (make <stretchy-vector>))
(add! sv 3) (add! sv 1) (add! sv 2) (add! sv 1)
(define d (make <deque>))
(push-last d 3) (push-last d 1) (push-last d 2) (push-last d 1)
(define a (make <array> dimensions: (vector 2 2) fill: 7))
(define t (make <table>))
(set! (element t 0) 'x)
(p \"sort v\" (method () (sort v)))
(p \"sort str\" (method () (sort (copy-sequence \"cab\"))))
(p \"rd v\" (method () (remove-duplicates v)))
(p \"union v\" (method () (union v (vector 5))))
(p \"rd sv\" (method () (remove-duplicates sv)))
(p \"remove! sv\" (method () (remove! (shallow-copy sv) 1)))
(p \"remove! d\" (method () (remove! (shallow-copy d) 1)))
(p \"rd! d\" (method () (remove-duplicates! (shallow-copy d))))
(p \"map a\" (method () (map identity a)))
(p \"as list a\" (method () (as <list> a)))
(p \"as vector a\" (method () (as <vector> a)))
(p \"as list t\" (method () (as <list> t)))
(p \"as string\" (method () (as <byte-string> (vector #\\a #\\b))))
(p \"shallow a\" (method () (shallow-copy a)))
(p \"map-as vector a\" (method () (map-as <vector> identity a)))
(p \"map t\" (method () (map identity t)))
(define big (make <table>))
(for ((i 0 (+ i 1))) ((= i 50)) (set! (element big i) i))
(p \"big\" (method () (list (size big) (element big 33))))
(p \"err\" (method () (error \"x ~a y\" 1 2 3)))
(p \"do a a\" (method () (do (method (x y) x) a a)))
(define r '())
(do (method (x y) (set! r (cons (vector x y) r))) (vector 1 2) t)
(p \"do v t\" (method () r))
(p \"map a a\" (method () (map list a a)))
(define-method initial-state ((c <pair>)) #f)
(p \"as vector list\" (method () (as <vector> (list 1 2))))
(p \"as sv list\" (method () (as <stretchy-vector> (list 1 2))))
(p \"sort v 2\" (method () (sort (vector 2 1))))
(p \"as bs list\" (method () (as <byte-string> (list #\\a #\\b))))
(p \"= lists\" (method () (list (= (list 1 2) '()) (= (list 1 2) (list 1 2)) (= '() '()))))"
  "sort v: #(1 1 2 3)
sort str: \"abc\"
rd v: #(3 1 2)
union v: #(3 1 2 1 5)
rd sv: {<stretchy-vector> 3 1 2}
remove! sv: {<stretchy-vector> 3 2}
remove! d: {<deque> 3 2}
rd! d: {<deque> 3 1 2}
map a: {<array> 7 7 7 7}
as list a: (7 7 7 7)
as vector a: #(7 7 7 7)
as list t: (x)
as string: \"ab\"
shallow a: {<array> 7 7 7 7}
map-as vector a: #(7 7 7 7)
map t: {table 0 => x}
big: (50 33)
err: \"ERR: x 1 y 2 3\"
do a a: #f
do v t: (#(1 x))
map a a: {<array> (7 7) (7 7) (7 7) (7 7)}
as vector list: #()
as sv list: {<stretchy-vector>}
sort v 2: #(1 2)
as bs list: \"\"
= lists: (#f #t #t)
")
 ;; remove!, concatenate-as and copy-sequence walk a list's pairs, as
 ;; in a compiled program, not a program's current-element (Bugs09 B2)
 (list-functions-and-pair-current-element
  "(define n 0)
(define-method current-element ((v <pair>) s)
  (set! n (+ n 1))
  (bind ((x (next-method))) (if (instance? x <integer>) (* x 10) x)))
(define-method p (name f) (set! n 0) (bind ((r (f))) (format #t \"~a: ~s calls ~a~%\" name r n)))
(p \"remove!\" (method () (remove! (list 1 2 3) 2)))
(p \"remove! 20\" (method () (remove! (list 1 2 3) 20)))
(p \"concatenate-as\" (method () (concatenate-as <vector> (list 1 2) (list 3))))
(p \"remove\" (method () (remove (list 1 2 3) 20)))
(p \"concatenate\" (method () (concatenate (list 1 2) (list 3))))
(p \"copy-sequence 1 3\" (method () (copy-sequence (list 1 2 3 4) start: 1 end: 3)))
(p \"replace-elements!\" (method () (replace-elements! (list 1 2 3 4) odd? (method (x) 0))))
(p \"reduce\" (method () (reduce + 0 (list 1 2))))
(p \"map\" (method () (map identity (list 1 2))))
(p \"as vector\" (method () (as <vector> (list 1 2))))
(p \"member?\" (method () (member? 10 (list 1 2))))"
  "remove!: (1 3) calls 0
remove! 20: (1 2 3) calls 0
concatenate-as: #(1 2 3) calls 0
remove: (10 30) calls 3
concatenate: (1 2 3) calls 0
copy-sequence 1 3: (20 30) calls 2
replace-elements!: (1 2 3 4) calls 4
reduce: 30 calls 2
map: (10 20) calls 2
as vector: #(10 20) calls 2
member?: #f calls 0
")
 ;; The library reads an array's keys itself, whatever a program's
 ;; key-sequence on <array> answers (Bugs09 B3)
 (array-key-sequence-method-leaves-library
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define a (make <array> dimensions: '(2 2) fill: 7))
(define-method key-sequence ((c <array>)) (list (list 0 0)))
(print (key-sequence a))
(print (try (method () (map identity a))))
(print (try (method () (shallow-copy a))))
(print (try (method () (= a a))))
(print (try (method () (size (as <table> a)))))
(print (try (method () (element (as <table> a) (vector 1 0)))))
(print (try (method () (map-into (make <array> dimensions: '(2 2)) identity a))))
(print (try (method () (map + a a))))"
  "((0 0))
{<array> 7 7 7 7}
{<array> 7 7 7 7}
#t
4
7
{<array> 7 7 7 7}
{<array> 14 14 14 14}
")
 ;; shallow-copy, add and add-new copy with the library's own
 ;; copy-sequence, not a program's (Bugs09 B4)
 (copy-sequence-methods-leave-library-copies
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-method copy-sequence ((c <pair>) #key start end) 'mine)
(define-method copy-sequence ((c <simple-object-vector>) #key start end) 'mine)
(define-method copy-sequence ((c <deque>) #key start end) 'mine)
(define-method copy-sequence ((c <byte-string>) #key start end) 'mine)
(define-method copy-sequence ((c <stretchy-vector>) #key start end) 'mine)
(print (try (method () (shallow-copy (list 1 2)))))
(print (try (method () (shallow-copy (vector 1 2)))))
(print (try (method () (shallow-copy \"ab\"))))
(print (try (method () (shallow-copy (as <deque> (vector 1 2))))))
(print (try (method () (shallow-copy (as <stretchy-vector> (vector 1 2))))))
(print (try (method () (add (as <deque> (vector 1 2)) 0))))
(print (try (method () (add-new (as <deque> (vector 1 2)) 0))))
(print (try (method () (add (as <stretchy-vector> (vector 1 2)) 0))))
(print (try (method () (add (vector 1 2) 0))))
(print (try (method () (copy-sequence (vector 1 2)))))
(define v (vector 1 2))
(define c (shallow-copy v))
(print (id? v c))"
  "(1 2)
#(1 2)
\"ab\"
{<deque> 1 2}
{<stretchy-vector> 1 2}
{<deque> 0 1 2}
{<deque> 0 1 2}
{<stretchy-vector> 1 2 0}
#(0 1 2)
mine
#f
")
 ;; The library copies a range into its own class for copying, whatever
 ;; a program's class-for-copy on <range> answers, and asks a program's
 ;; class for its own (Bugs09 B5)
 (class-for-copy-method-on-range
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define r (range from: 3 by: -1 size: 4))
(define-method class-for-copy ((c <range>)) (next-method))
(p \"class-for-copy\" (method () (class-for-copy r)))
(p \"sort\" (method () (sort r)))
(p \"remove\" (method () (remove r 1)))
(p \"union\" (method () (union r (list 5))))
(p \"map\" (method () (map identity r)))
(define-class <my-sv> (<stretchy-vector>))
(define-method class-for-copy ((c <my-sv>)) <list>)
(define m (make <my-sv>))
(add! m 1)
(p \"program class\" (method () (map identity m)))
(p \"program class add\" (method () (add m 2)))"
  "class-for-copy: {the class <range>}
sort: (0 1 2 3)
remove: (3 2 0)
union: (3 2 1 0 5)
map: (3 2 1 0)
program class: (1)
program class add: (2 1)
")
 ;; subsequence-position of an unbounded range signals a catchable
 ;; error instead of running out of memory (Bugs09 B6)
 (subsequence-position-of-unbounded-ranges
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(p 1 (method () (subsequence-position (range from: 0) (range from: 3))))
(p 2 (method () (subsequence-position (range from: 0) (list 3 4))))
(p 3 (method () (subsequence-position (list 1 2) (range from: 3))))
(p 4 (method () (subsequence-position (range from: 0) (range from: 3) count: 0)))
(p 5 (method () 'after))"
  "1: \"ERR: subsequence-position: the range is unbounded\"
2: 3
3: #f
4: #f
5: after
")
 ;; An unhandled error whose message names an object nested too deep
 ;; to print is still reported by its message (Bugs09 C3)
 (report-names-the-error-under-a-deep-object
  "(define-method deep (n) (for ((i 0 (+ i 1)) (l '() (list l))) ((= i n) l)))
(define d (deep 100000))
(print 'made)
(error \"boom ~s\" d)"
  "made
"
  :error "boom ((((((((((")
 ;; atan2 of a rational and a single float rounds the rational to a
 ;; single first (Bugs11 C8)
 (atan2-of-a-rational-and-a-single-float
  "(print (list (atan2 1/3 0.33333334s0) (atan2 0.1s0 1/7) (atan2 1/3 0.1s0) (atan2 22/7 3.3s4)))
(print (list (atan2 1/3 0.33333334) (atan2 3 0.1s0) (expt 0.1s0 1/3) (expt 1/3 0.1s0)))"
  "(0.7853982s0 0.61072594s0 1.2793396s0 0.000095238094s0)
(0.7853981533974485 1.5374753s0 0.4641589s0 0.8959585s0)
")
 ;; With nothing to write, replace-subsequence! does not walk its target:
 ;; start: may lie past its end or on a dotted tail (Bugs11 B3)
 (replace-subsequence-with-nothing
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<type-error>) 'type-error) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(p 1 (method () (replace-subsequence! (list* 1 2) \"\" start: 1)))
(p 2 (method () (replace-subsequence! (list* 1 2 3 4) '() start: 100)))
(p 3 (method () (replace-subsequence! (list* 1 2) \"\" start: 0)))
(p 4 (method () (replace-subsequence! (list 1 2) \"\" start: 3)))
(p 5 (method () (replace-subsequence! (list* 1 2) '(9) start: 1)))
(p 6 (method () (replace-subsequence! (vector 1 2) #() start: 5)))
(p 7 (method () (replace-subsequence! (list 1 2) '(9) start: 2)))"
  "1: (1 . 2)
2: (1 2 3 . 4)
3: (1 . 2)
4: (1 2)
5: type-error
6: #(1 2)
7: \"ERR: replace-subsequence!: the sequence is too short\"
")
 ;; member?, intersection and copy-sequence on a range whose elements and
 ;; answer fit do not overflow for the most negative integer or a ratio of
 ;; large terms (Bugs11 C6)
 (range-arithmetic-at-the-integer-limits
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(p 1 (method () (member? -4611686018427387904 (range from: 1.0 size: 3) test: =)))
(p 2 (method () (member? -4611686018427387904 (range from: 1.0 size: 3))))
(p 3 (method () (member? -4611686018427387903 (range from: 1.0 size: 3) test: =)))
(p 4 (method () (member? 3 (range from: 1/4611686018427387903 by: 1.0 size: 3) test: =)))
(p 5 (method () (as <list> (range from: 1/4611686018427387903 by: 1.0 size: 3))))
(p 6 (method () (member? 2147483648 (range from: 1/4611686018427387903 by: 1.0) test: =)))
(p 7 (method () (member? 1/3 (range from: 1/4611686018427387903 by: 1.0) test: =)))
(p 8 (method () (intersection (range from: 0 size: 3) (range from: 1/4611686018427387903 by: 1.0 size: 3) test: =)))
(p 9 (method () (bind ((r (range from: 4611686018427387902/4611686018427387903 size: 1))) (list (as <list> r) (size (copy-sequence r start: 1))))))
(p 10 (method () (bind ((r (range from: 4611686018427387903 size: 1))) (list (as <list> r) (size (copy-sequence r start: 1))))))
(p 11 (method () (member? 1.0 (range from: 1.0 by: -4611686018427387904))))
(p 12 (method () (intersection (range from: 0.0 size: 3) (range from: -4611686018427387904 size: 3) test: =)))
(p 13 (method () (intersection (range from: -4611686018427387904 size: 3) (range from: 0.0 size: 3) test: =)))
(p 14 (method () (member? 5 (range from: -4611686018427387904 by: 1.0) test: =)))"
  "1: #f
2: #f
3: #f
4: #f
5: (2.168404344971009e-19 1.0 2.0)
6: #t
7: #f
8: {range 1 by 1 size 2}
9: ((4611686018427387902/4611686018427387903) 0)
10: ((4611686018427387903) 0)
11: #t
12: {range 0 by 1 size 0}
13: {range 0 by 1 size 0}
14: #f
")
 ;; A bounded range of floats whose last element is past the largest
 ;; float: intersecting with it is a floating-point overflow (Bugs11 B2)
 (float-range-whose-last-element-overflows
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define big (range from: 1.0e308 by: 1.0e308 size: 5))
(p 1 (method () (size big)))
(p 2 (method () (intersection (range from: 0 size: 4) big test: =)))
(p 3 (method () (intersection (range from: 0.0 by: 1.0e308 size: 2) big)))
(p 4 (method () (intersection (range from: 0) big test: =)))"
  "1: 5
2: \"ERR: arithmetic error: floating-point-overflow\"
3: \"ERR: arithmetic error: floating-point-overflow\"
4: \"ERR: arithmetic error: floating-point-overflow\"
")
)
