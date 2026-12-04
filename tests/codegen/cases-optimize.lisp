;;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;;
;;;; Test programs for the optimizations (Phase 9), in the form of
;;;; cases.lisp: what is done inline, on types found or not, gives what the
;;;; generic functions give, errors included.

(
 (float-arithmetic
  "(define-method poly (x) (+ (* 2.0 x x) (* 3 x) 1))
   (define-method half-sum (n)
     (bind ((s 0.0))
       (for ((i 0 (+ i 1))) ((= i n) s)
         (set! s (+ s 0.5)))))
   (print (half-sum 10))
   (print (list (poly 2.0) (poly 2)))
   (print (list (+ 1 2.5) (- 1.5 1) (* 2 0.25) (/ 1 4.0) (/ 3.0 2) (- 2.5)))
   (print (bind ((x 1.0) (y 3.0)) (/ x y)))
   (print (list (< 1.0 2.0) (= 2.0 2.0) (> 1.5 0.5) (= 1 1.0) (< 1 1.5) (< 2.0 1)))
   (define make-adder (method (d) (bind ((x (* d 2.0))) (method (y) (+ x y)))))
   (print ((make-adder 1.5) 1.0))
   (bind ((x 0))
     (for ((i 0 (+ i 1))) ((= i 3)) (set! x (+ x 0.5)))
     (print x))
   (print (handler-case (/ 1.0 0.0) ((<error>) 'caught)))
   (print (handler-case (/ 1.0 0) ((<error>) 'caught)))
   (print (handler-case (+ 1.0 'a) ((<error>) 'caught)))"
  "5.0
(15.0 15.0)
(3.5 0.5 0.5 0.25 1.5 -2.5)
0.3333333333333333
(#t #t #t #t #t #f)
4.0
1.5
caught
caught
caught
")

 (mandelbrot
  "(define-method inside? (cr ci)
     (bind ((zr 0.0) (zi 0.0))
       (for ((i 0 (+ i 1)))
            ((or (= i 50) (> (+ (* zr zr) (* zi zi)) 4.0))
             (= i 50))
         (bind ((new-zr (+ (- (* zr zr) (* zi zi)) cr)))
           (set! zi (+ (* 2.0 zr zi) ci))
           (set! zr new-zr)))))
   (bind ((count 0))
     (for ((y 0 (+ y 1))) ((= y 5))
       (for ((x 0 (+ x 1))) ((= x 5))
         (when (inside? (- (* x 0.5) 1.5) (- (* y 0.5) 1.0))
           (set! count (+ count 1)) #f)))
     (print count))"
  "10
")

 (integer-arithmetic
  "(define big 4611686018427387903)
   (print (list (+ 2 3) (- 2 3) (* -4 5) (< -1 0) (= 7 7) (- 0 5) (- 5)))
   (print (handler-case (+ big 1) ((<error>) 'overflow)))
   (print (handler-case (* 4611686018427387903 2) ((<error>) 'overflow)))
   (print (handler-case (- (- big) 2) ((<error>) 'overflow)))
   (print (handler-case (+ 1 'a) ((<error>) 'caught)))
   (print (if 0 'true 'false))
   (print (if (< 2 1) 'true 'false))
   (print (+ 1/2 1))"
  "(5 -1 -20 #t #t -5 -5)
overflow
overflow
overflow
caught
true
false
3/2
"
  :compiler-only t)
 (sequence-inlines
  "(define v (vector 1 2 3))
   (define s \"abc\")
   (print (list (size v) (size s) (element v 2) (element s 1) (size '(1 2)) (size (range from: 0 size: 4))))
   (print (handler-case (element v 3) ((<error>) 'out-of-range)))
   (print (handler-case (element v -1) ((<error>) 'out-of-range)))
   (print (handler-case (element s 3) ((<error>) 'out-of-range)))
   (print (element v 5 default: 'none))
   (bind ((sum 0))
     (for-each ((x v) (y '(10 20 30 40))) () (set! sum (+ sum (* x y))))
     (print sum))
   (bind ((l '()))
     (for-each ((c s)) () (set! l (cons c l)))
     (print l))
   (print (map + '(1 2) #(10 20)))"
  "(3 3 3 #\\b 2 4)
out-of-range
out-of-range
out-of-range
none
140
(#\\c #\\b #\\a)
(11 22)
")

 (slot-inlines
  "(define-class <point> (<object>) (x init-keyword: x: init-value: 0) (y init-keyword: y:))
   (define-class <point3> (<point>) (z init-value: 9))
   (define-class <box> (<object>) (w type: <integer> init-value: 0))
   (define p (make <point> x: 1 y: 2))
   (define q (make <point3> y: 5))
   (set! (x p) 10)
   (set! (x q) (+ (x q) 1))
   (print (list (x p) (y p) (x q) (y q) (z q)))
   (print (handler-case (y (make <point>)) ((<error>) 'unbound)))
   (print (handler-case (z p) ((<error>) 'no-slot)))
   (print (handler-case (x 5) ((<error>) 'not-a-point)))
   (print (handler-case (set! (w (make <box>)) \"no\") ((<error>) 'type-error)))"
  "(10 2 1 5 9)
unbound
no-slot
not-a-point
type-error
")

 ;; A getter with a method of the program's: no longer done inline
 (slot-getter-method
  "(define-class <point> (<object>) (x init-keyword: x: init-value: 0))
   (define-method x ((s <symbol>)) 'symbol-x)
   (define p (make <point> x: 1))
   (print (list (x p) (x 'a)))"
  "(1 symbol-x)
")

 (argument-lists
  "(define sum-all
     (method (#rest xs)
       (bind ((total 0))
         (for-each ((x xs)) () (set! total (+ total x)))
         total)))
   (define count-args
     (method (#rest xs)
       (for ((l xs (cdr l)) (n 0 (+ n 1))) ((id? l '()) n))))
   (define keep (method (#rest xs) xs))
   (define stash #f)
   (define save (method (#rest xs) (set! stash xs) (size xs)))
   (define mk (method (#rest xs) (method () xs)))
   (print (list (sum-all) (sum-all 1) (sum-all 1 2 3 4 5 6 7 8 9 10 11 12)))
   (print (count-args 1 2 3 4 5 6 7 8 9))
   (define kept (keep 1 2 3))
   (keep 4 5 6)
   (save 7 8)
   (print (list kept stash ((mk 1 2))))
   (define keyed (method (a #key (b 10) c) (list a b c)))
   (print (list (keyed 1) (keyed 1 c: 3) (keyed 1 c: 3 b: 4 b: 5)))
   (print (handler-case (keyed 1 b:) ((<error>) 'odd)))
   (print (handler-case (keyed 1 d: 2) ((<error>) 'unknown)))
   (define k6 (method (a b c d e #key f g) (list a b c d e f g)))
   (print (k6 1 2 3 4 5 g: 7 f: 6))
   (define rk (method (#rest r #key a) (list r a)))
   (print (rk a: 1))"
  "(0 1 78)
9
((1 2 3) (7 8) (1 2))
((1 10 #f) (1 10 3) (1 4 3))
odd
unknown
(1 2 3 4 5 6 7)
((a: 1) 1)
")

 (known-functions
  "(define count-down (method (n acc) (if (= n 0) acc (count-down (- n 1) (+ acc 1)))))
   (print (count-down 1000000 0))
   (define even2? (method (n) (if (= n 0) #t (odd2? (- n 1)))))
   (define odd2? (method (n) (if (= n 0) #f (even2? (- n 1)))))
   (print (even2? 100001))
   (define g (method () 1))
   (set! g (method () 2))
   (print (g))
   (print (handler-case (later 1) ((<error>) 'unbound)))
   (define later (method (x) x))
   (print (later 2))"
  "1000000
#f
2
unbound
2
")

 (tak-integers
  "(define-method tak (x y z)
     (if (< y x)
         (tak (tak (- x 1) y z) (tak (- y 1) z x) (tak (- z 1) x y))
         z))
   (print (tak 18 12 6))"
  "7
")

 (tak-mixed
  "(define-method tak (x y z)
     (if (< y x)
         (tak (tak (- x 1) y z) (tak (- y 1) z x) (tak (- z 1) x y))
         z))
   (print (list (tak 18 12 6) (tak 3.0 2 1)))"
  "(7 2)
")

 ;; Calls not in tail position go to the specialized entry, their
 ;; keywords matched when compiling: the leftmost of repeated ones, a
 ;; default seeing the parameters before it, a captured, assigned keyword
 ;; parameter.  Keywords not known when compiling, or not taken, go to the
 ;; uniform entry.
 (spec-keywords
  "(define area (method (w #key (h w) (scale 1)) (* (* w h) scale)))
   (print (list (area 3) (area 3 h: 5) (area 3 scale: 10 h: 4) (area 3 h: 1 h: 9)))
   (define key h:)
   (print (list (area 2 key 7) (apply area (list 2 scale: 3))))
   (print (handler-case (area 2 depth: 1) ((<error>) 'caught)))
   (print (handler-case (area 2 h:) ((<error>) 'caught)))
   (define counter
     (method (start #key (by 1))
       (bind ((bump (method () (set! by (+ by 1)) by)))
         (bump)
         (list start by (bump)))))
   (print (counter 10 by: 5))
   (define-method label ((x <object>) #key (prefix \"#\")) (concatenate prefix (format #f \"~a\" x)))
   (print (list (label 1) (label 2 prefix: \"n\")))
   (print (handler-case (label 3 suffix: \"x\") ((<error>) 'caught)))"
  "(9 15 120 3)
(14 12)
caught
caught
(10 6 7)
(\"#1\" \"n2\")
caught
")

 ;; A method inlined into itself: a keyword argument that names one of
 ;; its own parameters passes the caller's value, not the copy's
 ;; (Bugs06 C1); so through a second method inlined first.
 (self-inlined-keyword-arguments
  "(define-method f (x #key (acc 0))
  (if (= x 0) acc (f (- x 1) acc: x)))
(define-method sw (n #key a b)
  (if (= n 0) (list a b) (sw (- n 1) a: b b: a)))
(define-method g (x y #key k)
  (if (= x 0) (list y k) (g (- x 1) 'new k: y)))
(define-method ping (x #key (acc '())) (if (= x 0) acc (pong (- x 1) acc: (cons x acc))))
(define-method pong (x #key (acc '())) (ping x acc: acc))
(print (list (f 3) (f 1) (sw 1 a: 'x b: 'y) (sw 2 a: 'x b: 'y) (g 1 'old) (ping 3)))"
  "(1 1 (y x) (x y) (new old) (1 2 3))
")

 ;; Doubles passed to the specialized entry unboxed
 (spec-doubles
  "(define norm (method (x y) (sqrt (+ (* x x) (* y y)))))
   (define sum-norms
     (method (n) (for ((i 0 (+ i 1)) (acc 0.0 (+ acc (norm 3.0 4.0)))) ((= i n) acc))))
   (print (sum-norms 1000))"
  "5000.0
")

 ;; A specialized entry whose body makes tail calls has its own copy of
 ;; the body, whose tail calls are ordinary calls of uniform entries:
 ;; entered a million times, and starting a million tail calls, in a 256 KB
 ;; stack.
 (spec-tail-calls
  "(define down (method (n #key (step 1)) (if (<= n 0) 'done (down (- n step) step: step))))
   (define ping (method (n #key (tag 'ping)) (if (= n 0) tag (pong (- n 1) tag: 'pong))))
   (define pong (method (n #key (tag 'pong)) (if (= n 0) tag (ping (- n 1) tag: 'ping))))
   (print (list (down 1000000) (down 1000000 step: 3) (ping 1000001)))
   (bind ((count 0))
     (for ((i 0 (+ i 1))) ((= i 1000000))
       (if (id? (down 2 step: 1) 'done) (set! count (+ count 1)) #f))
     (print count))"
  "(done done pong)
1000000
")

 ;; make of a class the program defines calls its maker; slot types, typed
 ;; binds and instance? tests give types (the last only in their branch).
 (types-make-slots-tests
  "(define-class <point> (<object>) (x type: <integer> init-value: 0 init-keyword: x:) (y init-keyword: y:))
   (define sum-x
     (method (n) (for ((i 0 (+ i 1)) (acc 0 (+ acc (x (make <point> x: i y: 'b))))) ((= i n) acc))))
   (print (sum-x 1000))
   (define twice
     (method (v)
       (if (instance? v <integer>)
           (+ v v)
           (if (not (instance? v <double-float>)) 'other (* v 2.0)))))
   (print (list (twice 3) (twice 1.5) (twice 'a)))
   (define f (method (z) (bind (((k <integer>) (* z 2))) (+ k 1))))
   (print (f 5))
   (print (handler-case (f 'a) ((<error>) 'not-a-number)))
   (print (handler-case (make <point> x: 'no) ((<error>) 'bad-type)))
   (define-class <special> (<object>))
   (define-method make ((c (singleton <special>)) #rest args) 'made-specially)
   (print (make <special>))"
  "499500
(6 3.0 other)
11
not-a-number
bad-type
made-specially
")

 ;; Closures and instances that cannot outlive the function making them are
 ;; on its stack; any that might -- kept, signalled, in a loop's variables,
 ;; passed in a tail call -- are not.
 (stack-objects
  "(define-class <box> (<object>) (v init-keyword: v:))
   (define store #f)
   (define keeper (method (b) (set! store b) 'kept))
   (define peek (method (b) (v b)))
   (define pass-on (method (b) (peek b)))
   (define tail-pass (method (b) (pass-on b)))
   (define run
     (method ()
       (bind ((a (make <box> v: 1)) (b (make <box> v: 2)) (c (make <box> v: 3)))
         (keeper a)
         (list (peek b) (tail-pass c)))))
   (print (run))
   (print (v store))
   (define closures
     (method (n)
       (bind ((fs '()))
         (for ((i 0 (+ i 1))) ((= i n) (map (method (f) (f)) fs))
           (bind ((f (method () (* i 10))))
             (set! fs (cons f fs)))))))
   (print (closures 3))
   (define local-calls
     (method (n)
       (for ((i 0 (+ i 1))
             (acc 0 (bind ((g (method (x) (+ x i)))) (+ acc (g 1) (g 2)))))
            ((= i n) acc))))
   (print (local-calls 100))
   (define caught
     (method ()
       (bind ((b (make <box> v: 9)))
         (handler-case (begin (peek b) (error \"oops ~a\" b))
           ((<error> condition: c) c)))))
   (print (instance? (caught) <error>))
   (define same (method (x y) (id? x y)))
   (define ids (method () (bind ((b (make <box>))) (list (same b b) (same b 1)))))
   (print (ids))
   (define apply-twice (method (f v) (f (f v))))
   (define adder
     (method (k) (bind ((add (method (v) (+ v k)))) (list (apply-twice add 1) (add 10)))))
   (print (adder 5))
   (define keep #f)
   (define leak (method (k) (bind ((c (method () k))) (set! keep c) (c))))
   (print (list (leak 1) (keep)))"
  "(2 3)
1
(20 10 0)
10200
#t
(#t #f)
(11 15)
(1 1)
")
 (known-double-contagion
  ;; One argument a known double: the value is a double, unboxed, whatever
  ;; the other argument turns out to be.
  "(define scale (method (x n) (/ (* 3.0 x) n)))
   (define f (method (n) (- (scale 2 n) 1.0)))
   (print (list (f 2) (f 3/2) (f 4.0)))
   (define g (method (y) (+ 1.5 y)))
   (print (g 1))
   (g 'a)"
  "(2.0 3.0 0.5)
2.5
"
  :error "")
 (float-chain-to-unknown
  ;; Three or more arguments: a step whose value is a double, unboxed, is
  ;; boxed when the next step's other argument is not known to be a double.
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
   (define x 1/2)
   (print (list (* 1.5 2.0 x) (+ 1.5 2.5 x)))
   (define-method f3 (a b c) (* a b c))
   (print (f3 1.5 2.0 1/2))
   (define-method f2 ((a <double-float>) b) (- a 0.5 b))
   (print (f2 1.5 1/4))
   (print (try (method () (/ 1.0e300 1.5 0.0))))
   (define-method g ((a <double-float>) (b <double-float>) c) (+ a b c 1))
   (print (list (g 1.0 2.0 3) (g 1.0 2.0 1/2)))"
  "(1.5 4.5)
1.5
0.75
\"ERR: division by zero\"
(7.0 4.5)
")
 (float-minus-integer-signed-zero
  ;; 0.0 minus the integer 0 is +0.0, and -0.0 minus it -0.0, inline as
  ;; well (a C compiler may not fold 0.0 - (double)i into -(double)i).
  "(define-method k (n) (- 0.0 (modulo n 100)))
   (define-method k3 (n) (- -0.0 (modulo n 100)))
   (define-method k4 (n) (- 1.5 (modulo n 100)))
   (print (list (k 0) (k 5) (k3 0) (k3 5) (k4 0) (k4 5)))
   (print (list (- 0.0 0) (- -0.0 0) (- 0 0.0) (- 0 -0.0)))"
  "(0.0 -5.0 -0.0 -5.0 1.5 -3.5)
(0.0 -0.0 0.0 0.0)
")
 (next-method-arguments
  ;; (next-method) with the method's own arguments, captured or not
  "(define-class <a> (<object>))
   (define-class <b> (<a>))
   (define-method w ((x <a>) y) (list 'a y))
   (define-method w ((x <b>) y) (cons (next-method) (next-method x 2)))
   (print (w (make <b>) 1))
   (define-method v ((x <a>) #rest r) r)
   (define-method v ((x <b>) #rest r) (list (next-method) (next-method x 9)))
   (print (v (make <b>) 1 2))
   (define-method u ((x <a>)) 'a)
   (define-method u ((x <b>)) (bind ((n next-method)) (list (n) 'b)))
   (print (u (make <b>)))"
  "((a 1) a 2)
((1 2) (9))
(a b)
")
 ;; Local loops, one in tail position in the other, which it jumps back
 ;; to: their value bound, an argument, in a list, or returned (Bugs06 C3).
 (nested-contified-loops
  "(define x
  (bind-methods ((outer (i)
                   (bind-methods ((inner (j) (if (> j 2) j (inner (+ j 1)))))
                     (if (> i 3) (inner 0) (outer (+ i 1))))))
    (outer 0)))
(define-method f (n)
  (+ 1 (bind-methods ((outer (i)
                         (bind-methods ((inner (j) (if (> j 2) j (inner (+ j 1)))))
                           (if (> i n) (inner 0) (outer (+ i 1))))))
          (outer 0))))
(define-method g (n)
  (bind-methods ((outer (i)
                   (bind-methods ((inner (j) (if (> j 2) (list i j) (inner (+ j 1)))))
                     (if (> i n) (inner 0) (outer (+ i 1))))))
    (list (outer 0))))
(define-method h (n)
  (bind-methods ((outer (i)
                   (bind-methods ((inner (j) (if (> j 2) j (inner (+ j 1)))))
                     (if (> i n) (inner 0) (outer (+ i 1))))))
    (outer 0)))
(print (list x (f 3) (g 3) (h 3) (+ (h 1) 10)))"
  "(3 4 ((4 3)) 3 13)
")
 ;; A local method called once, not in tail position -- in a bind-exit --
 ;; where the value goes on to a label of its own: a loop's result form,
 ;; the base case of a local loop, a nested bind-methods (Bugs08 C3).
 (single-contified-call-in-a-loop-result
  "(define-method t1 (n)
  (list (dotimes (i n (bind-methods ((g () i)) (bind-exit (k) (g)))))))
(define-method t2 (c)
  (list (for ((i 0 (+ i 1))) ((= i 2) (bind-methods ((f () i)) (bind-exit (k) (when c (k 9)) (f)))))))
(define-method t3 ()
  (list (for ((i 0 (+ i 1)))
             ((= i 2) (bind-methods ((f (n) (if (= n 0) i (f (- n 1))))) (bind-exit (k) (f 3)))))))
(define-method t4 ()
  (list (bind-methods ((g (x) (if (= x 0) (bind-methods ((f () x)) (bind-exit (k) (f))) (g (- x 1)))))
          (g 2))))
(define-method t5 ()
  (list (bind-methods ((g () 1)) (bind-methods ((f () 2) (h () (f))) (bind-exit (k) (h))))))
(define-method t6 (c)
  (list (while c (set! c #f) (bind-methods ((f () 1)) (bind-exit (k) (f))))))
(print (list (t1 2) (t2 #f) (t2 #t) (t3) (t4) (t5) (t6 #t)))"
  "((2) (2) (9) (2) (0) (2) (#f))
")
 ;; A tail call in a local method compiled into its caller returns from
 ;; the caller only if the method's values are the caller's.  Here they
 ;; are bound, or an exit's, so the caller answers one value (Bugs08 C4).
 (contified-tail-call-is-not-the-callers
  "(define-method t1 () (bind-methods ((g () (floor/ 7 2))) (bind ((x (g))) x)))
(define-method t2 () (bind-methods ((g () (floor/ 7 2))) (bind-exit (k) (k (g)))))
(define-method t3 () (bind-methods ((g (n) (if (> n 0) (g (- n 1)) (floor/ 7 2)))) (bind ((x (g 3))) x)))
(define-method t4 () (bind-methods ((g () (floor/ 7 2))) (g)))
(for-each ((f (list t1 t2 t3 t4))) () (print (bind ((#rest r (f))) r)))"
  "(3)
(3)
(3)
(3 1)
")
 ;; A cond of hundreds of clauses and an and of hundreds of forms, nested
 ;; deeper than the C is indented (Bugs06 C4): returned, and as an argument.
 (long-cond-and-and
  #.(format nil "(define-method f (x)
  (cond ~{((= x ~d) ~:*~d)~^ ~}
        ((instance? x <integer>) (+ x 1))
        (else: 'none)))
(define-method g (x) (list (and ~{(< ~d x)~^ ~})))
(print (list (f 0) (f 150) (f 299) (f 1000) (f 'a) (g 300) (g 299)))"
            (loop for i below 300 collect i)
            (loop for i below 300 collect i))
  "(0 150 299 1001 none (#t) (#f))
")
 (exit-from-loop
  ;; An exit called in a local loop function is a jump
  "(define find (method (l limit)
     (bind-exit (return)
       (for-each ((x l)) () (when (> x limit) (return x)))
       #f)))
   (print (list (find '(1 5 9 2) 4) (find '(1 2) 4)))
   (define nested (method (l)
     (bind-exit (outer)
       (for-each ((x l)) ()
         (bind-exit (inner)
           (for-each ((y x)) ()
             (when (= y 0) (inner 'zero))
             (when (< y 0) (outer y)))))
       'none)))
   (print (list (nested '((1 0 2) (3))) (nested '((1 2) (3 -4 0)))))
   (define cleanup (method (l)
     (bind ((log '()))
       (list (bind-exit (done)
               (for-each ((x l)) ()
                 (unwind-protect (when (= x 2) (done x))
                   (set! log (cons x log)))))
             log))))
   (print (cleanup '(1 2 3)))"
  "(5 #f)
(none -4)
(2 (2 1))
")
 (inline-integers
  ;; modulo, remainder, =hash, the predicates and typed slot setters inline
  "(print (list (modulo 7 3) (modulo -7 3) (modulo 7 -3) (modulo -7 -3)
                (remainder 7 3) (remainder -7 3) (remainder 7 -3)))
   (print (list (zero? 0) (zero? 0.0) (positive? -1) (negative? -1.5)
                (even? 4) (odd? 4) (odd? -3)))
   (print (= (=hash 5) (=hash 5)))
   (define-class <c> (<object>) (n type: <integer> init-value: 0))
   (define c (make <c>))
   (set! (n c) 3)
   (print (n c))
   (define put (method (x) (set! (n c) x)))
   (put 'a)"
  "(1 2 -2 -1 1 -1 1)
(#t #t #f #t #t #f #t)
#t
3
"
  :error "")
 (sorting
  ;; sort: stable, by <, by a test, of lists, vectors and strings
  "(print (sort '(3 1 2 1.5 -4)))
   (print (sort (vector 3 1 2) test: >))
   (print (sort \"hello\"))
   (print (sort '((b . 1) (a . 1) (c . 0)) test: (method (x y) (< (cdr x) (cdr y)))))
   (print (sort '()))
   (print (concatenate \"ab\" \"\" \"cd\"))
   (print (concatenate \"ab\" '(#\\c)))"
  "(-4 1 1.5 2 3)
#(3 2 1)
\"ehllo\"
((c . 0) (b . 1) (a . 1))
()
\"abcd\"
\"abc\"
")
 ;; Chapter 8: a float result too large for its format is an error, though
 ;; the result is not used
 (float-overflow-unused
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-method f (x) (/ x 1.0e-300) 'done)
(print (try (method () (f 1.0e300))))
(define-method g (x) (* x 1.0e300) 'done)
(print (try (method () (g 1.0e300))))
(define-method h (x) (+ x 1.7e308) 'done)
(print (try (method () (h 1.7e308))))
(define-method k ((x <double-float>)) (- x 1.7e308) 'done)
(print (try (method () (k -1.7e308))))
(define-method m (x) (bind ((y (* x x))) 'done))
(print (try (method () (m 1.0e200))))"
  "\"ERR: arithmetic error: floating-point-overflow\"
\"ERR: arithmetic error: floating-point-overflow\"
\"ERR: arithmetic error: floating-point-overflow\"
\"ERR: arithmetic error: floating-point-overflow\"
\"ERR: arithmetic error: floating-point-overflow\"
")
 ;; An <extended-float> stays one through arithmetic done unboxed.
 (extended-float-contagion
  "(define e (as <extended-float> 1.5))
(define-method g (x) (object-class (* (* x 2.0) 1.0)))
(print (g e))
(print (+ (identity e) 2.5 1))"
  "{the class <extended-float>}
5.0l0
")
 ;; An <extended-float> literal is a number to id?, case and select: it
 ;; is id? to an equal extended float made when the program runs.
 (extended-float-literal-identity
  "(define e (as <extended-float> 2))
(print (list (id? e 2.0l0) (id? 2.0l0 e) (case e ((2.0l0) 'ext) (else: 'none)) (select e id? ((2.0l0) 'ext) (else: 'none))))
(define-method m (x) (list (id? x 1.5l0) (case x ((1.5l0) 'yes) (else: 'no))))
(print (list (m (as <extended-float> 1.5)) (m 1.5) (m 'a)))"
  "(#t #t ext ext)
((#t yes) (#f no) (#f no))
")
 ;; An <extended-float> made through a class found by direct-subclasses,
 ;; with the class never named, stays one too.
 (extended-float-by-reflection
  "(define-method g (x) (object-class (* (* x 2.0) 1.0)))
(define e (last (direct-subclasses <float>)))
(print (list e (g (as e 1))))"
  "({the class <extended-float>} {the class <extended-float>})
")
 ;; A function that makes functions is copied into only so many of its
 ;; calls; the rest call it (Bugs11 C5)
 (many-calls-of-a-function-that-makes-functions
  "(define-method guard (n f) (handler-case (list n (f)) ((<error> condition: c) (list n (quote failed)))))
(define total 0)
(set! total (+ total (cadr (guard 0 (method () (if (= 0 13) (error \"unlucky\") 0))))))
(set! total (+ total (cadr (guard 1 (method () (if (= 1 13) (error \"unlucky\") 1))))))
(set! total (+ total (cadr (guard 2 (method () (if (= 2 13) (error \"unlucky\") 2))))))
(set! total (+ total (cadr (guard 3 (method () (if (= 3 13) (error \"unlucky\") 3))))))
(set! total (+ total (cadr (guard 4 (method () (if (= 4 13) (error \"unlucky\") 4))))))
(set! total (+ total (cadr (guard 5 (method () (if (= 5 13) (error \"unlucky\") 5))))))
(set! total (+ total (cadr (guard 6 (method () (if (= 6 13) (error \"unlucky\") 6))))))
(set! total (+ total (cadr (guard 7 (method () (if (= 7 13) (error \"unlucky\") 7))))))
(set! total (+ total (cadr (guard 8 (method () (if (= 8 13) (error \"unlucky\") 8))))))
(set! total (+ total (cadr (guard 9 (method () (if (= 9 13) (error \"unlucky\") 9))))))
(set! total (+ total (cadr (guard 10 (method () (if (= 10 13) (error \"unlucky\") 10))))))
(set! total (+ total (cadr (guard 11 (method () (if (= 11 13) (error \"unlucky\") 11))))))
(set! total (+ total (cadr (guard 12 (method () (if (= 12 13) (error \"unlucky\") 12))))))
(print (guard 13 (method () (error \"unlucky\"))))
(set! total (+ total (cadr (guard 14 (method () (if (= 14 13) (error \"unlucky\") 14))))))
(set! total (+ total (cadr (guard 15 (method () (if (= 15 13) (error \"unlucky\") 15))))))
(set! total (+ total (cadr (guard 16 (method () (if (= 16 13) (error \"unlucky\") 16))))))
(set! total (+ total (cadr (guard 17 (method () (if (= 17 13) (error \"unlucky\") 17))))))
(set! total (+ total (cadr (guard 18 (method () (if (= 18 13) (error \"unlucky\") 18))))))
(set! total (+ total (cadr (guard 19 (method () (if (= 19 13) (error \"unlucky\") 19))))))
(set! total (+ total (cadr (guard 20 (method () (if (= 20 13) (error \"unlucky\") 20))))))
(set! total (+ total (cadr (guard 21 (method () (if (= 21 13) (error \"unlucky\") 21))))))
(set! total (+ total (cadr (guard 22 (method () (if (= 22 13) (error \"unlucky\") 22))))))
(set! total (+ total (cadr (guard 23 (method () (if (= 23 13) (error \"unlucky\") 23))))))
(set! total (+ total (cadr (guard 24 (method () (if (= 24 13) (error \"unlucky\") 24))))))
(set! total (+ total (cadr (guard 25 (method () (if (= 25 13) (error \"unlucky\") 25))))))
(set! total (+ total (cadr (guard 26 (method () (if (= 26 13) (error \"unlucky\") 26))))))
(set! total (+ total (cadr (guard 27 (method () (if (= 27 13) (error \"unlucky\") 27))))))
(set! total (+ total (cadr (guard 28 (method () (if (= 28 13) (error \"unlucky\") 28))))))
(set! total (+ total (cadr (guard 29 (method () (if (= 29 13) (error \"unlucky\") 29))))))
(set! total (+ total (cadr (guard 30 (method () (if (= 30 13) (error \"unlucky\") 30))))))
(set! total (+ total (cadr (guard 31 (method () (if (= 31 13) (error \"unlucky\") 31))))))
(set! total (+ total (cadr (guard 32 (method () (if (= 32 13) (error \"unlucky\") 32))))))
(set! total (+ total (cadr (guard 33 (method () (if (= 33 13) (error \"unlucky\") 33))))))
(set! total (+ total (cadr (guard 34 (method () (if (= 34 13) (error \"unlucky\") 34))))))
(set! total (+ total (cadr (guard 35 (method () (if (= 35 13) (error \"unlucky\") 35))))))
(set! total (+ total (cadr (guard 36 (method () (if (= 36 13) (error \"unlucky\") 36))))))
(set! total (+ total (cadr (guard 37 (method () (if (= 37 13) (error \"unlucky\") 37))))))
(set! total (+ total (cadr (guard 38 (method () (if (= 38 13) (error \"unlucky\") 38))))))
(set! total (+ total (cadr (guard 39 (method () (if (= 39 13) (error \"unlucky\") 39))))))
(set! total (+ total (cadr (guard 40 (method () (if (= 40 13) (error \"unlucky\") 40))))))
(set! total (+ total (cadr (guard 41 (method () (if (= 41 13) (error \"unlucky\") 41))))))
(set! total (+ total (cadr (guard 42 (method () (if (= 42 13) (error \"unlucky\") 42))))))
(set! total (+ total (cadr (guard 43 (method () (if (= 43 13) (error \"unlucky\") 43))))))
(set! total (+ total (cadr (guard 44 (method () (if (= 44 13) (error \"unlucky\") 44))))))
(set! total (+ total (cadr (guard 45 (method () (if (= 45 13) (error \"unlucky\") 45))))))
(set! total (+ total (cadr (guard 46 (method () (if (= 46 13) (error \"unlucky\") 46))))))
(set! total (+ total (cadr (guard 47 (method () (if (= 47 13) (error \"unlucky\") 47))))))
(set! total (+ total (cadr (guard 48 (method () (if (= 48 13) (error \"unlucky\") 48))))))
(set! total (+ total (cadr (guard 49 (method () (if (= 49 13) (error \"unlucky\") 49))))))
(set! total (+ total (cadr (guard 50 (method () (if (= 50 13) (error \"unlucky\") 50))))))
(set! total (+ total (cadr (guard 51 (method () (if (= 51 13) (error \"unlucky\") 51))))))
(set! total (+ total (cadr (guard 52 (method () (if (= 52 13) (error \"unlucky\") 52))))))
(set! total (+ total (cadr (guard 53 (method () (if (= 53 13) (error \"unlucky\") 53))))))
(set! total (+ total (cadr (guard 54 (method () (if (= 54 13) (error \"unlucky\") 54))))))
(set! total (+ total (cadr (guard 55 (method () (if (= 55 13) (error \"unlucky\") 55))))))
(set! total (+ total (cadr (guard 56 (method () (if (= 56 13) (error \"unlucky\") 56))))))
(set! total (+ total (cadr (guard 57 (method () (if (= 57 13) (error \"unlucky\") 57))))))
(set! total (+ total (cadr (guard 58 (method () (if (= 58 13) (error \"unlucky\") 58))))))
(set! total (+ total (cadr (guard 59 (method () (if (= 59 13) (error \"unlucky\") 59))))))
(print total)"
  "(13 failed)
1757
")
)
