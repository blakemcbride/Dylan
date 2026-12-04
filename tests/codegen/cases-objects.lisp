;;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;;
;;;; Test programs for the object system (Phase 5), in the form of
;;;; cases.lisp; :compile-error "text" means the program must be rejected
;;;; with a message containing the text.

(
 ;; Chapter 10's double: the most specific method runs; a singleton is
 ;; more specific than any class; next-method calls the next one.
 (double
  "(define-method double ((thing <number>)) (+ thing thing))
   (print (double 5))
   (define-method double ((thing <integer>)) (* thing 2))
   (print (double 5))
   (define-method double ((thing (singleton 'cup))) 'pint)
   (print (double 'cup))
   (define-method double ((num <float>)) (print \"doubling a floating-point number\") (next-method))
   (print (double 10.5))
   (print (double 1/2))"
  "10
10
pint
\"doubling a floating-point number\"
21.0
1
")

 ;; With no more methods, next-method is #f.
 (no-next-method
  "(define-method nm ((x <integer>)) (if next-method 'has-next 'none))
   (define-method nm ((x <number>)) 'number)
   (define-method only ((x <integer>)) (if next-method 'has 'none))
   (print (list (nm 1) (nm 1.5) (only 3)))"
  "(has-next number none)
")

 ;; next-method with no arguments passes the method's own; with
 ;; arguments, those.  A next-method kept and called later still has
 ;; them.
 (next-method
  "(define-class <a> (<object>))
   (define-class <b> (<a>))
   (define-class <c> (<b>))
   (define-method describe ((x <a>) #rest more) (list 'a more))
   (define-method describe ((x <b>) #rest more) (list 'b (next-method)))
   (define-method describe ((x <c>) #rest more) (list 'c (next-method x 1 2)))
   (print (describe (make <c>) 9))
   (define-method later ((x <b>)) (method () (next-method)))
   (define-method later ((x <a>)) 'from-a)
   (print ((later (make <c>))))"
  "(c (b (a (1 2))))
from-a
")

 ;; The next method is the one the call's dispatch found (chapter 10): a
 ;; method attached or replaced after that, while the method runs or
 ;; before a kept next-method is called, does not change it, nor what it
 ;; calls next (Bugs07 B2).
 (next-method-as-dispatched
  "(define-method g ((x <object>)) 'object)
(define-method add-number-method ()
  (define-method g ((x <number>)) 'number))
(define-method g ((x <integer>))
  (add-number-method)
  (list 'integer (next-method)))
(print (g 1))
(print (g 1))
(define-method g1 ((x <object>)) 'old)
(define-method g1 ((x <integer>)) next-method)
(define nm (g1 1))
(define-method g1 ((x <object>)) 'new)
(print (nm))
(define-method g2 ((x <object>)) 'object)
(define-method g2 ((x <integer>)) next-method)
(define nm2 (g2 1))
(print (nm2))
(define-method g2 ((x <number>)) (list 'number (next-method)))
(print (nm2))
(print ((g2 1)))
(define-method g3 ((x <object>)) (list 'object x))
(define-method g3 ((x <integer>))
  (define-method g3 ((x <object>)) (list 'new-object x))
  (map (method (y) (next-method y)) (list x 5)))
(print (g3 1))
(print (g3 2))
(define make-m
  (method (tag)
    (define-method g4 ((x <object>)) (list tag x))))
(make-m 'first)
(define-method g4 ((x <integer>)) next-method)
(define nm4 (g4 1))
(make-m 'second)
(print (nm4))
(print ((g4 2)))
(define-method g5 ((x <object>) #rest r) (list 'object r))
(define-method g5 ((x <integer>) #rest r)
  (define-method g5 ((x <number>) #rest r) (list 'number r (next-method)))
  (list 'integer (next-method) (next-method x 9)))
(print (g5 1 2))
(print (g5 1 2))"
  "(integer object)
(integer number)
old
object
object
(number object)
((object 1) (object 5))
((new-object 2) (new-object 5))
(first 1)
(second 2)
(integer (object (2)) (object (9)))
(integer (number (2) (object (2))) (number (9) (object (9))))
")

 ;; The same, with the next method called again after each change, and a
 ;; kept one called before and after more: each call costs the same,
 ;; however many changes there have been (Bugs08 C25).
 (next-method-as-dispatched-again
  "(define-method h ((x <object>)) (list 'object x))
(define-method h ((x <number>)) (list 'number (next-method)))
(define-method replace-object (i) (define-method h ((x <object>)) (list 'object i)))
(define-method h ((x <integer>))
  (for ((i 0 (+ i 1)) (seen '() (cons (next-method) seen)))
       ((= i 3) (reverse! seen))
    (replace-object i)))
(print (h 7))
(print (h 7))
(define-method k ((x <object>)) 'old-object)
(define-method k ((x <integer>)) (method () (next-method)))
(define kept (k 1))
(define-method k ((x <object>)) 'new-object)
(print (list (kept) (kept)))
(define-method k ((x <object>)) 'newer-object)
(print (list (kept) ((k 1))))
(define-method base ((x <object>)) 0)
(define-method set-hook (i) (define-method hook ((x <integer>)) i))
(define-method base ((x <integer>))
  (for ((i 0 (+ i 1)) (sum 0 (+ sum 1 (next-method))))
       ((= i 100000) sum)
    (set-hook i)))
(print (base 1))"
  "((number (object 7)) (number (object 7)) (number (object 7)))
((number (object 2)) (number (object 2)) (number (object 2)))
(old-object old-object)
(old-object newer-object)
100000
")

 ;; Classes neither of which is a subclass of the other are ordered by
 ;; the precedence list of the argument's class.
 (multiple-inheritance
  "(define-class <p> (<object>))
   (define-class <q> (<object>))
   (define-class <pq> (<p> <q>))
   (define-class <qp> (<q> <p>))
   (define-method which ((x <p>)) 'p)
   (define-method which ((x <q>)) 'q)
   (print (list (which (make <pq>)) (which (make <qp>))))
   (print (all-superclasses <pq>))"
  "(p q)
({the class <pq>} {the class <p>} {the class <q>} {the class <object>})
")

 ;; Multimethods: specializers compared left to right.  Singletons of
 ;; numbers, characters, #f, ratios and classes.
 (multimethods-and-singletons
  "(define-method show ((a <integer>) (b <integer>)) 'int-int)
   (define-method show ((a <number>) (b <integer>)) 'num-int)
   (define-method show ((a <integer>) (b <number>)) 'int-num)
   (define-method show ((a (singleton 0)) (b <number>)) 'zero-num)
   (print (list (show 1 2) (show 1.5 2) (show 1 2.5) (show 0 2) (show 0 2.5)))
   (define-method lit ((x (singleton #\\a))) 'char-a)
   (define-method lit ((x (singleton #f))) 'false)
   (define-method lit ((x (singleton 1/2))) 'half)
   (define-method lit ((x (singleton <integer>))) 'the-integer-class)
   (define-method lit ((x <object>)) 'other)
   (print (list (lit #\\a) (lit #f) (lit (/ 1 2)) (lit <integer>) (lit 'z) (lit 0.5)))"
  "(int-int num-int int-num zero-num zero-num)
(char-a false half the-integer-class other other)
")

 ;; Dispatch on the built-in classes.
 (built-in-classes
  "(define-method kind ((x <list>)) 'list)
   (define-method kind ((x <pair>)) 'pair)
   (define-method kind ((x <string>)) 'string)
   (define-method kind ((x <symbol>)) 'symbol)
   (define-method kind ((x <keyword>)) 'keyword)
   (define-method kind ((x <character>)) 'char)
   (define-method kind ((x <float>)) 'float)
   (define-method kind ((x <rational>)) 'rational)
   (define-method kind ((x <function>)) 'function)
   (define-method kind ((x <object>)) 'object)
   (print (list (kind '()) (kind '(1)) (kind \"s\") (kind 'a) (kind b:) (kind #\\c)
                (kind 1.5) (kind 3) (kind 1/3) (kind kind) (kind car) (kind #t)))"
  "(list pair string symbol keyword char float rational rational function function object)
")

 ;; Chapter 6's <rectangle>, to the type error at its end.
 (rectangle
  "(define-class <rectangle> (<object>)
     (top type: <integer> init-value: 0 init-keyword: top:)
     (left type: <integer> init-value: 0 init-keyword: left:)
     (bottom type: <integer> init-value: 100 init-keyword: bottom:)
     (right type: <integer> init-value: 100 init-keyword: right:))
   (define my-rectangle (make <rectangle> top: 50 left: 50))
   (print (top my-rectangle))
   (print (bottom my-rectangle))
   (print (set! (bottom my-rectangle) 55))
   (print (bottom my-rectangle))
   (set! (bottom my-rectangle) 'foo)"
  "50
100
55
55
"
  :error "foo is not an instance of")

 ;; Slot allocations (chapter 6): class slots shared by subclasses'
 ;; instances, each-subclass slots one per class, constant slots, init
 ;; functions called for each instance, and the error of an
 ;; uninitialized slot.
 (slot-allocation
  "(define-class <counter> (<object>)
     (count allocation: class init-value: 0)
     (kind allocation: each-subclass init-value: 'base)
     (version allocation: constant init-value: 1)
     (name init-keyword: name:)
     (stamp init-function: (method () (list 'fresh))))
   (define-class <sub> (<counter>))
   (define a (make <counter> name: 'a))
   (define b (make <sub>))
   (set! (count a) 5)
   (print (count b))
   (set! (kind b) 'sub)
   (print (list (kind a) (kind b)))
   (print (version a))
   (print (name a))
   (print (stamp b))
   (print (id? (stamp a) (stamp b)))
   (print (name b))"
  "5
(base sub)
1
a
(fresh)
#f
"
  :error "the slot name is not initialized")

 (required-init-keyword
  "(define-class <req> (<object>) (x required-init-keyword: x:))
   (print (x (make <req> x: 3)))
   (make <req>)"
  "3
"
  :error "required init-keyword is missing")
 (make-unknown-keyword
  "(define-class <req> (<object>) (x init-keyword: x:))
   (make <req> x: 1 y: 2)"
  ""
  :error "keyword argument not accepted")
 ;; The arguments after the required ones are first checked to be
 ;; keyword/value pairs, then their keys to be accepted: through a generic
 ;; function, a method called directly, apply and make alike (Bugs07 B17)
 (keyword-pairs-checked-first
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-method f ((x <integer>) #key a) a)
(print (try (method () (f 1 d: 10 99))))
(print (try (method () (f 1 d: 10 5 6))))
(print (try (method () (f 1 d: 10))))
(print (try (method () (f 1 a: 10 d:))))
(print (try (method () ((method (x #key a) a) 1 d: 10 99))))
(print (try (method () ((method (x #key a) a) 1 d: 10 5 6))))
(print (try (method () (apply f 1 '(d: 10 99)))))
(define-generic-function g (x #key a))
(define-method g ((x <integer>) #key a) a)
(print (try (method () (g 1 d: 10 99))))
(print (try (method () (g 1 d: 10 5 6))))
(print (try (method () (g 1 d: 10))))
(define-class <c> (<object>) (s init-keyword: s:))
(print (try (method () (make <c> d: 10 99))))
(print (try (method () (make <c> d: 10 5 6))))
(print (try (method () (make <c> d: 10))))
(print (f 1 a: 5))"
  "\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: keyword argument not accepted: d:\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: keyword argument not accepted: d:\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: keyword argument not accepted: d:\"
5
")
 ;; The same for next-method given arguments of its own, and for a #key
 ;; method of a generic function that takes only #rest (Bugs08 L6)
 (keyword-pairs-checked-for-next-method
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-method nm ((x <object>) #key a) (list 'object a))
(define-method nm ((x <integer>) #key a) (next-method x a: 1 99))
(print (try (method () (nm 1))))
(define-method nm2 ((x <object>) #key a) (list 'object a))
(define-method nm2 ((x <integer>) #key a) (next-method x 99))
(print (try (method () (nm2 1))))
(define-method nm3 ((x <object>) #key a) (list 'object a))
(define-method nm3 ((x <integer>) #key a) (next-method x \"a\" 99))
(print (try (method () (nm3 1))))
(define-method nm4 ((x <object>) #key a) (list 'object a))
(define-method nm4 ((x <integer>) #key a) (next-method x a: 5))
(print (try (method () (nm4 1))))
(define-generic-function gg (x #rest r))
(define-method gg ((x <integer>) #key a) a)
(print (try (method () (gg 1 2))))
(print (try (method () (gg 1 a: 2))))"
  "\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
(object 5)
\"ERR: the arguments after the required ones are not keyword/value pairs\"
2
")

 ;; initialize methods, their keywords accepted by make, and the method
 ;; on <object> as their next method.
 (initialize
  "(define-class <point> (<object>)
     (x init-keyword: x: init-value: 0) (y init-keyword: y: init-value: 0) sum)
   (define-method initialize ((p <point>) #key scale)
     (next-method)
     (set! (sum p) (* (+ (x p) (y p)) (if scale scale 1))))
   (define p (make <point> x: 2 y: 3 scale: 10))
   (print (list (x p) (y p) (sum p)))
   (print (sum (make <point>)))"
  "(2 3 50)
0
")

 ;; Chapter 6's filtered and virtual slots: <view>, <displaced-view> and
 ;; <shape>.
 (filtered-slots
  "(define-class <view> (<object>) (position init-keyword: position:))
   (define-class <displaced-view> (<view>) (position allocation: virtual))
   (define-method position ((v <displaced-view>)) (list 'displaced (next-method v)))
   (define-method (setter position) ((v <displaced-view>) new)
     (next-method v (list 'undisplaced new)))
   (define v (make <displaced-view> position: 'p0))
   (print (position v))
   (set! (position v) 'p1)
   (print (position v))
   (print (position (make <view> position: 'plain)))
   (define-class <shape> (<view>) (image allocation: virtual) (cached-image init-value: #f))
   (define-method image ((s <shape>))
     (or (cached-image s) (set! (cached-image s) (list 'image-of (position s)))))
   (define-method (setter image) ((s <shape>) new) (set! (cached-image s) new))
   (define s (make <shape> position: 'here))
   (print (image s))
   (set! (image s) 'replaced)
   (print (image s))"
  "(displaced p0)
(displaced (undisplaced p1))
plain
(image-of here)
replaced
")

 ;; Chapter 6: a generic function accepts the keywords its applicable
 ;; methods accept, or any if one has #rest.
 (generic-keywords
  "(define-generic-function area (shape #key))
   (define-method area ((s <integer>) #key units) (list s units))
   (define-method area ((s <float>) #rest r #key) (list s r))
   (print (area 3 units: 'cm))
   (print (area 1.5 anything: 1))
   (area 3 color: 'red)"
  "(3 cm)
(1.5 (anything: 1))
"
  :error "keyword argument not accepted")

 (no-applicable-method
  "(define-method f ((x <integer>)) x)
   (print (f 1))
   (f 'a)"
  "1
"
  :error "no applicable method for f")
 (no-methods
  "(define-generic-function empty (x)) (empty 1)"
  ""
  :error "no applicable method for empty")

 ;; A method called directly checks its specializers.
 (direct-call-checks
  "(define m (method ((x <integer>)) x))
   (print (m 1))
   (define-method f ((x <integer>)) (list 'f x))
   (print ((find-method f (list <integer>)) 4))
   (m 'a)"
  "1
(f 4)
"
  :error "a is not an instance of")

 ;; Reflection (chapters 10 and 11).
 (reflection
  "(define-class <animal> (<object>))
   (define-class <dog> (<animal>))
   (define-class <cat> (<animal>))
   (print (direct-subclasses <animal>))
   (print (direct-superclasses <dog>))
   (print (list (subclass? <dog> <animal>) (subclass? <animal> <dog>)))
   (print (list (instance? 3 <rational>) (instance? 'x (singleton 'x)) (instance? 'y (singleton 'x))))
   (define-method speak ((x <animal>)) 'noise)
   (define-method speak ((x <dog>)) 'woof)
   (print (method-specializers (find-method speak (list <dog>))))
   (print (applicable-method? (find-method speak (list <dog>)) (make <cat>)))
   (print (method-specializers (car (sorted-applicable-methods speak (make <dog>)))))
   (print (find-method speak (list <cat>)))
   (print (object-class (make <dog>)))
   (print (all-superclasses <dog>))
   (print (list (speak (make <dog>)) (speak (make <cat>))))"
  "({the class <dog>} {the class <cat>})
({the class <animal>})
(#t #f)
(#t #t #f)
({the class <dog>})
#f
({the class <dog>})
#f
{the class <dog>}
({the class <dog>} {the class <animal>} {the class <object>})
(woof noise)
")

 ;; Calls through generic functions are proper tail calls too.
 (generic-tail-calls
  "(define-method count-down ((n <integer>)) (if (= n 0) 'done (count-down (- n 1))))
   (print (count-down 1000000))
   (define-method ping ((n <integer>)) (if (= n 0) 'ping (pong (- n 1))))
   (define-method pong ((n <integer>)) (if (= n 0) 'pong (ping (- n 1))))
   (print (ping 1000001))"
  "done
pong
")

 ;; What the static program cannot do.
 (dynamic-superclass
  "(define c (method () <object>)) (define-class <x> ((c)))"
  ""
  :compile-error "a superclass must be a class known at compile time"
  :compiler-only t)
 ;; A variable defined by define and as a generic function: an error when
 ;; the second definition runs (chapters 4 and 6).
 (variable-and-generic
  "(define g 1) (define-method g (x) x)"
  ""
  :error "g is defined both as a variable and as a generic function")
 ;; A method not congruent with its generic function: an error when its
 ;; define-method runs (chapter 6)
 (not-congruent
  "(define-method h (x) x) (define-method h (x y) x)"
  ""
  :error "the parameter list of a method of h is not congruent with its generic function")
 (dynamic-specializer
  "(define-method i ((x (singleton (list 1)))) x)"
  ""
  :compile-error "a specializer must be a class or a singleton known at compile time"
  :compiler-only t)
 (assign-class
  "(define-class <z> (<object>)) (set! <z> 3)"
  ""
  :error "<z> holds a class or generic function and cannot be assigned")
 ;; Chapter 5: assigning a read-only variable -- a class's, or a
 ;; define-generic-function's -- is an error when the set! runs; one that
 ;; never runs is no error, and one before the definition finds no value.
 (read-only-assigned-when-run
  "(define-method try (thunk)
  (handler-case (thunk)
    ((<error> condition: c) (format #t \"error: ~a~%\" (condition-format-string c)))))
(try (method () (print <p>)))
(try (method () (print g)))
(try (method () (set! <p> 3)))
(try (method () (set! g 3)))
(define-class <p> (<object>))
(define-generic-function g (x))
(define-generic-function (setter gg) (v x))
(try (method () (set! <p> 3)))
(try (method () (set! g 3)))
(try (method () (set! (setter gg) 3)))
(try (method () (set! <integer> 3)))
(print (instance? (make <p>) <p>))
(define-method g ((x <integer>)) (* x 2))
(print (g 4))
(print (list <p> g <integer>))
(define-method never () (set! <p> 3))
(print 'ran)"
  "error: the variable <p>@dylan-user has no value
error: the variable g@dylan-user has no value
error: the variable <p>@dylan-user has no value
error: the variable g@dylan-user has no value
error: <p> holds a class or generic function and cannot be assigned
error: g holds a class or generic function and cannot be assigned
error: (setter gg) holds a class or generic function and cannot be assigned
error: <integer> holds a class or generic function and cannot be assigned
#t
8
({the class <p>} {the generic function g} {the class <integer>})
ran
")

 ;; define-slot on a singleton gives the one object a slot (chapter 6):
 ;; instance or constant, initialized when the define-slot runs, more
 ;; specific than its class's slot of the same getter.
 (define-slot-singleton
  "(define-class <point> (<object>) (x init-value: 0 init-keyword: x:))
   (define p (make <point> x: 1))
   (define q (make <point> x: 2))
   (define-slot (singleton p) color init-value: 'red)
   (print (color p))
   (set! (color p) 'blue)
   (print (color p))
   (print (handler-case (color q) ((<error>) 'no-color-for-q)))
   (define-slot (singleton q) weight type: <integer> init-function: (method () 42))
   (print (weight q))
   (print (handler-case (begin (set! (weight q) 'heavy) 'set) ((<error>) 'type-error)))
   (define-slot (singleton p) kind allocation: constant init-value: 'special)
   (print (kind p))
   (define-slot (singleton 7) seven-name init-value: \"seven\")
   (print (seven-name 7))
   (define-slot (singleton p) label)
   (print (list (slot-initialized? p label) (slot-initialized? p color)))
   (set! (label p) \"P\")
   (print (list (label p) (slot-initialized? p label)))
   (define give-p-x (method () (define-slot (singleton p) x init-value: 99)))
   (print (list (x p) (x q)))
   (give-p-x)
   (set! (x q) 3)
   (print (list (x p) (x q)))
   (print (handler-case (define-slot p y) ((<error>) 'not-a-singleton)))"
  "red
blue
no-color-for-q
42
type-error
special
\"seven\"
(#f #t)
(\"P\" #t)
(1 2)
(99 3)
not-a-singleton
")

 ;; A define-slot on a singleton and a define-method on a singleton of
 ;; the same object have the same specializers: the later replaces the
 ;; earlier (chapter 10), though the define-slot's owner is known only
 ;; when the program runs; on singletons of other objects, both stay
 ;; (Bugs07 C7).
 ;; A define-slot's options are evaluated before its getter is made a
 ;; generic function: one that signals leaves the getter undefined
 ;; (Bugs07 B11).
 (define-slot-option-signals
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <base> (<object>) (b1 init-value: 1))
(print (try (method () (define-slot <base> extra init-value: (error \"boom\")) 'done)))
(print (try (method () (extra (make <base>)))))
(print (try (method () (slot-descriptor (make <base>) extra))))"
  "\"ERR: boom\"
\"ERR: the variable extra@dylan-user has no value\"
\"ERR: the variable extra@dylan-user has no value\"
")
 (define-slot-singleton-and-method-replace
  "(define-method h ((x <integer>)) 'int)
(define-slot (singleton 7) h init-value: \"slot\")
(define-method h ((x (singleton 7))) (list 'seven (next-method)))
(print (list (h 7) (h 8) (size (generic-function-methods h))))
(define-method k ((x <integer>)) 'int)
(define-method k ((x (singleton 7))) (list 'seven (next-method)))
(define-slot (singleton 7) k init-value: \"kslot\")
(print (list (k 7) (k 9) (size (generic-function-methods k))))
(define o (vector 1))
(define-method m ((x <vector>)) 'vec)
(define-slot (singleton o) m init-value: \"mslot\")
(define-method m ((x (singleton 7))) 'seven)
(print (list (m o) (m 7) (m (vector 2))))
(define-method p ((x <object>)) 'obj)
(define-slot (singleton 'a) p init-value: \"pslot\")
(define-method p ((x (singleton 'a))) (list 'a (next-method)))
(define-method p ((x (singleton 'b))) 'b)
(print (list (p 'a) (p 'b) (p 'c)))"
  "((seven int) int 2)
(\"kslot\" int 2)
(\"mslot\" seven vec)
((a obj) b obj)
")

 (define-slot-singleton-class-allocation
  "(define-slot (singleton 1) z allocation: class)"
  ""
  :compile-error "the slot of a singleton must be instance, constant or virtual")

 (define-slot-singleton-init-keyword
  "(define-slot (singleton 1) z init-keyword: z:)"
  ""
  :compile-error "the slot of a singleton takes no init-keyword")

 (found-by-the-book
  ;; Values of an earlier call not taken for those of a function written
  ;; in C; each-subclass slots start uninitialized; map of an array keeps
  ;; its dimensions.
  "(define-method g () (list (values 1 2) 3))
   (bind ((a b (g))) (print (list a b)))
   (define-method h () (values 1 2) (identity 5))
   (bind ((a b (h))) (print (list a b)))
   (define-class <e> (<object>) (s allocation: each-subclass))
   (define e (make <e>))
   (print (slot-initialized? e s))
   (set! (s e) 4)
   (print (list (slot-initialized? e s) (s e)))
   (define a (make <array> dimensions: '(2 3) fill: 1))
   (set! (aref a 1 2) 5)
   (define b (map (method (x) (+ x 1)) a))
   (print (list (dimensions b) (aref b 0 0) (aref b 1 2)))
   (define-class <f> (<e>))
   (s (make <f>))
   (print 'not-reached)"
  "((1 3) #f)
(5 #f)
#f
(#t 4)
((2 3) 2 6)
"
  :error "")
 (local-method
  ;; A define-method that refers to local variables, in a file with a
  ;; header.
  "module: dylan-user

(bind ((k 1))
  (define-method f ((x <integer>)) (+ x k)))
(print (f 1))"
  "2
")

 ;; Classes whose C names would be names the runtime uses for other things
 (runtime-c-names
  "(define-class <cell> (<object>) (v init-keyword: v:))
   (define-class <count> (<object>) (n init-value: 3))
   (define-class <of> (<object>))
   (define-class <subtype> (<of>))
   (print (list (v (make <cell> v: 1)) (n (make <count>)) (make <of>) (make <subtype>)))
   (print (instance? (make <subtype>) <of>))"
  "(1 3 {instance of <of>} {instance of <subtype>})
#t
")

 ;; Chapter 11: all-superclasses, direct-superclasses and slot-descriptors
 ;; answer an empty sequence for a sealed class -- the manual's sealed
 ;; classes (chapters 12 and 14) as well as one seal has sealed.
 (sealed-reflection
  "(for-each ((c (list <integer> <double-float> <ratio> <real> <list> <pair> <byte-string>
                       <simple-object-vector> <character> <object>)))
             ()
     (format #t \"~s ~s ~s ~s~%\" c (size (all-superclasses c)) (size (direct-superclasses c))
             (size (slot-descriptors c))))
   (define-class <s> (<object>) a)
   (seal <s>)
   (format #t \"~s ~s ~s~%\" (all-superclasses <s>) (direct-superclasses <s>) (size (slot-descriptors <s>)))"
  "{the class <integer>} 0 0 0
{the class <double-float>} 0 0 0
{the class <ratio>} 0 0 0
{the class <real>} 0 0 0
{the class <list>} 0 0 0
{the class <pair>} 0 0 0
{the class <byte-string>} 0 0 0
{the class <simple-object-vector>} 0 0 0
{the class <character>} 2 1 0
{the class <object>} 1 0 0
() () 0
")

 ;; Chapter 6: a generic function's keys must be accepted by each of its
 ;; methods, by naming them after #key or by #rest.
 (generic-keys-accepted
  "(define-generic-function g (a #key foo))
   (define-method g (a #key bar foo) (list bar foo))
   (define-method g ((a <integer>) #rest r) r)
   (print (g 'x foo: 1))
   (print (g 3 foo: 2))
   (define-generic-function h (a #key))
   (define-method h (a #key z) z)
   (print (h 1 z: 5))"
  "(#f 1)
(foo: 2)
5
")

 (generic-keys-not-accepted
  "(define-generic-function g (a #key foo))
   (define-method g (a #key bar) 1)
   (print (g 1))"
  ""
  :error "a method of g does not accept the keys its generic function names: foo:")

 ;; Chapter 6: a redefined slot's type must be within the inherited one's
 (slot-type-narrowed
  "(define-class <a> (<object>) (v type: <number> init-value: 0 init-keyword: v:))
   (define-class <b> (<a>) (v type: <integer> init-value: 3 init-keyword: v:))
   (print (v (make <b>)))
   (define-class <c> (<object>) (w type: <object> init-value: 1))
   (define-class <d> (<c>) (w type: <real> init-value: 2))
   (print (w (make <d>)))"
  "3
2
")

 (slot-type-widened
  "(define-class <a> (<object>) (v type: <number> init-value: 0 init-keyword: v:))
   (define-class <b> (<a>) (v type: <string> init-value: \"s\" init-keyword: v:))
   (print (v (make <b>)))"
  ""
  :error "not a subtype of")

 ;; Chapter 6: a slot's type and initial value are evaluated after the
 ;; class's variable is defined, so they may name the class.
 (slot-names-its-class
  "(define-class <node> (<object>)
     (next type: <node> init-keyword: next:)
     (kind init-value: <node>)
     (maker init-function: (method () <node>)))
   (define n1 (make <node>))
   (define n2 (make <node> next: n1))
   (print (id? (next n2) n1))
   (print (id? (kind n2) <node>))
   (print (id? (maker n2) <node>))
   (print (handler-case (make <node> next: 5) ((<error>) 'refused)))
   (print (slot-type (first (slot-descriptors <node>))))"
  "#t
#t
#t
refused
{the class <node>}
")

 ;; Chapter 11: slot-value with a superclass's slot descriptor reaches the
 ;; slot where the instance's class keeps it, under multiple inheritance
 ;; too; a descriptor of a class the object is not an instance of, even
 ;; one with the same getter, is an error.
 (slot-value-inherited
  "(define-class <a> (<object>) (aa init-value: 'a-slot))
   (define-class <b> (<object>) (bb init-value: 'b-slot)
     (cc allocation: class init-value: 3) (ee allocation: each-subclass init-value: 4))
   (define-class <c> (<a> <b>))
   (define-class <z> (<object>) (zz init-value: 'z-slot) (aa init-value: 'z-aa))
   (define c (make <c>))
   (define sd (method (class name)
     (find-key (slot-descriptors class) (method (s) (id? (slot-getter s) name)))))
   (define bd (element (slot-descriptors <b>) (sd <b> bb)))
   (print (slot-value c bd))
   (set! (slot-value c bd) 'new-b)
   (print (list (aa c) (bb c)))
   (print (slot-value c (element (slot-descriptors <a>) (sd <a> aa))))
   (define try (method (f) (handler-case (f) ((<error>) 'refused))))
   (print (try (method () (slot-value c (element (slot-descriptors <z>) (sd <z> zz))))))
   (print (try (method () (slot-value c (element (slot-descriptors <z>) (sd <z> aa))))))
   (print (try (method () (set! (slot-value c (element (slot-descriptors <z>) (sd <z> aa))) 1))))
   (print (list (aa c) (bb c)))
   (define bs (slot-descriptors <b>))
   (print (list (slot-value c (element bs (sd <b> cc))) (slot-value c (element bs (sd <b> ee)))))
   (set! (slot-value c (element bs (sd <b> cc))) 30)
   (set! (slot-value c (element bs (sd <b> ee))) 40)
   (print (list (cc c) (ee c) (cc (make <b>)) (ee (make <b>))))
   (define-class <d> (<c>) (dd init-value: 'd-slot))
   (print (slot-value (make <d>) bd))"
  "b-slot
(a-slot new-b)
a-slot
refused
refused
refused
(a-slot new-b)
(3 4)
(30 40 30 4)
b-slot
")
 ;; slot-initialized? asks the most specific definition of the slot: a
 ;; subclass's class, each-subclass or virtual one, not the instance
 ;; storage the superclass's leaves it (chapter 6; Bugs08 C17, C18)
 (slot-initialized-by-the-most-specific-definition
  "(define-class <a> (<object>) (x init-value: 1))
(define-class <b> (<a>) (x init-value: 2 allocation: class))
(define b (make <b>))
(print (list (x b) (slot-initialized? b x) (slot-initialized? (make <a>) x)))
(define-class <p> (<object>) (y init-value: 1))
(define-class <q> (<p>) (y init-value: 2 allocation: each-subclass))
(print (list (slot-initialized? (make <q>) y) (slot-initialized? (make <p>) y)))
(define-class <s> (<object>) (z))
(define-class <t> (<s>) (z allocation: each-subclass))
(define t1 (make <t>))
(print (slot-initialized? t1 z))
(set! (z (make <t>)) 5)
(print (list (slot-initialized? t1 z) (z t1)))
(define-class <view> (<object>) (position init-keyword: position:))
(define-class <dv> (<view>) (position allocation: virtual))
(define-method position ((v <dv>)) (next-method))
(print (list (slot-initialized? (make <dv>) position) (slot-initialized? (make <view>) position)))"
  "(2 #t #t)
(#t #t)
#f
(#t 5)
(#t #f)
")
 ;; A getter, slot-value and a define-slot answer one value, whatever
 ;; values the slot's init function gives (Bugs08 C16)
 (slot-init-function-values-do-not-leak
  "(define-slot <symbol> zs init-function: (method () (values 3 1)))
(print (bind ((a b (zs 'c))) (list a b)))
(print (bind ((a b (slot-value 'd (slot-descriptor 'd zs)))) (list a b)))
(define-class <a> (<object>))
(define a1 (make <a>))
(define-method addq () (define-slot <a> q init-function: (method () (values 1 2 3))))
(print (bind ((#rest r (addq))) r))
(print (q a1))
(define-class <e> (<object>))
(define e1 (make <e>))
(define-slot <e> w init-function: (method () (values 7 8)))
(print (list (bind ((#rest r (w e1))) r) (bind ((#rest r (slot-value e1 (slot-descriptor e1 w)))) r)))"
  "(3 #f)
(3 #f)
(q)
1
((7) (7))
")
 ;; A subclass that defines the slot again keeps it as its own definition
 ;; says: with a superclass's descriptor, slot-value and its setter use
 ;; that definition's type and allocation (chapters 6 and 11; Bugs08 C7).
 (slot-value-with-a-redefined-slot
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <a> (<object>) (x type: <number> init-value: 1))
(define-class <b> (<a>) (x type: <integer> init-value: 2))
(define-class <c> (<a>) (x type: <number> init-value: 3 allocation: class))
(define-class <v> (<a>) (x type: <number> allocation: virtual))
(define-method x ((v <v>)) 'virtual)
(define-class <e> (<a>) (x type: <number> init-value: 4 allocation: each-subclass))
(define-class <u> (<object>) (z init-value: 0))
(define sa (first (slot-descriptors <a>)))
(define b (make <b>))
(print (try (method () (set! (slot-value b sa) 1.5))))
(set! (slot-value b sa) 7)
(print (list (x b) (slot-value b sa)))
(define c (make <c>))
(print (list (x c) (slot-value c sa)))
(set! (slot-value c sa) 30)
(print (list (x c) (x (make <c>))))
(print (try (method () (slot-value (make <v>) sa))))
(print (list (slot-value (make <e>) sa) (try (method () (slot-value (make <u>) sa))) (slot-value (make <a>) sa)))"
  "\"ERR: 1.5 is not an instance of {the class <integer>}\"
(7 7)
(3 3)
(30 30)
\"ERR: slot-value: a virtual slot has no storage: {slot x}\"
(4 \"ERR: slot-value: the object does not have the slot: {instance of <u>}\" 1)
")

 ;; Chapter 10: define-generic-function after define-method has made the
 ;; generic function declares its parameters, #key and #rest among them,
 ;; if the methods are congruent with them.
 (generic-declared-after-methods
  "(define-method f1 (x #key a) (list x a))
   (define-generic-function f1 (x #key a))
   (define-method f2 (x #rest r) (list x r))
   (define-generic-function f2 (x #rest r))
   (define-method f3 (x) x)
   (define-generic-function f3 (x))
   (define-method f4 (x #key a) (list x a))
   (define-generic-function f4 (x #rest r))
   (define-method f5 (x #key a b) (list x a b))
   (define-generic-function f5 (x #key a))
   (print (list (f1 1 a: 2) (f2 1 2 3) (f3 4) (f4 1 a: 5) (f5 1 a: 5)))
   (bind ((#rest r (function-arguments f1))) (print r))
   (bind ((#rest r (function-arguments f2))) (print r))"
  "((1 2) (1 (2 3)) 4 (1 5) (1 5 #f))
(1 #f (a:))
(1 #t #f)
")

 (generic-declared-after-methods-not-congruent
  "(define-method g1 (x) x)
   (define-generic-function g1 (x y))"
  ""
  :error "the parameter list of a method of g1 is not congruent with its generic function")

 ;; The reflective functions: define-slot answers the slot's name
 ;; (chapter 6); function-arguments of the predefined functions follows
 ;; their signatures (chapter 10); a slot made without a type is of type
 ;; <object>; find-method with a list of the wrong length answers #f;
 ;; as answers an object already of the class unchanged (chapter 11).
 (reflection-results
  "(define-class <pt> (<object>))
   (print (list (define-slot <pt> px init-value: 1) (define-slot <pt> getter: py)))
   (for-each ((f (list make initialize error signal cerror range)))
     ()
     (bind ((#rest r (function-arguments f))) (print r)))
   (print (map slot-type (slot-descriptors <simple-error>)))
   (define-method fm (x y) 1)
   (print (list (find-method fm (list <object>)) (find-method fm (list <object> <object> <object>))
                (instance? (find-method fm (list <object> <object>)) <method>)))
   (define v (vector 1))
   (define l (list 1))
   (print (list (id? (as <collection> v) v) (id? (as <explicit-key-collection> v) v)
                (id? (as <sequence> v) v) (id? (as <collection> l) l)))"
  "(px py)
(1 #t #f)
(1 #t #f)
(1 #t #f)
(1 #t #f)
(2 #t #f)
(0 #f (from: up-to: through: by: size:))
#({the class <object>} {the class <object>})
(#f #f #t)
(#t #t #t #t)
")

 ;; #t and #f are of an internal class, <boolean>, which no program can
 ;; name; <object> is abstract, so make of it is an error.
 (boolean-class-and-abstract-object
  "(define-method msg (thunk)
     (handler-case (thunk)
       ((<error> condition: c)
        (apply format #f (condition-format-string c) (condition-format-arguments c)))))
   (print (list (object-class #t) (object-class #f) (id? (object-class #t) (object-class #f))))
   (print (list (all-superclasses (object-class #t)) (instance? #f <object>)))
   (print (msg (method () (make (object-class #t)))))
   (print (msg (method () (make <object>))))
   (print (msg (method () (make <pair>))))
   (define-class <plain> (<object>))
   (print (object-class (make <plain>)))"
  "({the class <boolean>} {the class <boolean>} #t)
(() #t)
\"cannot make an instance of this class: {the class <boolean>}\"
\"cannot make an instance of this class: {the class <object>}\"
\"cannot make an instance of this class: {the class <pair>}\"
{the class <plain>}
")

 ;; slot-descriptors: the slots of each direct superclass in turn, each
 ;; where it first appears (a more specific definition in its place), then
 ;; the class's own; the runtime's own slots, which no program can name,
 ;; are left out.
 (slot-descriptors-order
  "(define-method names (c)
     (map (method (s) (list (slot-getter s) (slot-type s))) (slot-descriptors c)))
   (define-class <a> (<object>) (a))
   (define-class <b> (<object>) (b))
   (define-class <ab> (<a> <b>) (c))
   (define-class <x> (<a>) (x))
   (define-class <xy> (<x> <b>) (y))
   (define-class <base> (<object>) (s type: <number>))
   (define-class <b1> (<base>) (t1))
   (define-class <b3> (<base>) (s type: <integer>) (t3))
   (define-class <e> (<b1> <b3>) (w))
   (define-class <a2> (<object>) (p) (q))
   (define-class <v2> (<a2>) (p) (r))
   (define-class <my-error> (<simple-error>) (extra))
   (define-class <pc> (<object>) (%secret))
   (for-each ((c (list <ab> <xy> <e> <v2> <my-error> <pc>))) ()
     (print (map first (names c))))
   (print (second (first (names <e>))))
   (print (map (method (c) (size (slot-descriptors c)))
               (list <array> <vector> <table> <deque> <stretchy-vector> <range>
                     <restart> <simple-restart>)))"
  "#({the generic function a} {the generic function b} {the generic function c})
#({the generic function a} {the generic function x} {the generic function b} {the generic function y})
#({the generic function s} {the generic function t1} {the generic function t3} {the generic function w})
#({the generic function p} {the generic function q} {the generic function r})
#({the generic function condition-format-string} {the generic function condition-format-arguments} {the generic function extra})
#({the generic function %secret})
{the class <integer>}
(0 0 0 0 0 0 0 0)
")

 (subclasses-of-library-collections
  "(define-method msg (thunk)
     (handler-case (thunk)
       ((<error> condition: c)
        (apply format #f (condition-format-string c) (condition-format-arguments c)))))
   (define-class <my-table> (<table>) (label init-value: 'x))
   (define-class <my-deque> (<deque>) (label init-value: 'd))
   (define-class <my-sv> (<stretchy-vector>) (label init-value: 's))
   (define-class <my-range> (<range>) (label init-value: 'r))
   (bind ((t (make <my-table>)))
     (set! (element t 'a) 1)
     (print (list (label t) (element t 'a) (size t))))
   (bind ((d (make <my-deque>)))
     (push d 1) (push-last d 2)
     (print (list (label d) (size d) (as <list> d))))
   (bind ((v (make <my-sv>)))
     (add! v 1) (add! v 2)
     (print (list (label v) (size v) (as <list> v))))
   (bind ((r (make <my-range>)))
     (print (list (label r) (size r) (first r) (element r 5))))
   (print (msg (method () (make <my-sv> size: 2))))
   (print (msg (method () (make <my-range> from: 3))))
   (print (as <list> (make <range> from: 3 by: 2 size: 3)))"
  "(x 1 1)
(d 2 (1 2))
(s 2 (1 2))
(r #f 0 5)
{<my-sv> #f #f}
\"keyword argument not accepted: from:\"
(3 5 7)
")

 (define-class-slot-twice
  "(define-class <a> (<object>) (x) (x init-value: 2))"
  ""
  :compile-error "define-class slots: x appears twice")

 (uninitialized-slot-messages
  "(define-method msg (thunk)
     (handler-case (thunk)
       ((<error> condition: c)
        (list (condition-format-string c) (condition-format-arguments c)))))
   (define-class <b> (<object>) (x))
   (print (msg (method () (x (make <b>)))))
   (print (first (second (msg (method () (slot-value (make <b>) (first (slot-descriptors <b>))))))))"
  "(\"the slot x is not initialized\" ())
{instance of <b>}
")

 ;; Chapter 6, "Adding Slots After Instance Creation": an instance made
 ;; before define-slot added a typed slot takes its initial value when the
 ;; define-slot runs, and the value is checked against the slot's type, as
 ;; make checks it.
 (define-slot-initial-value-type
  "(define-method msg (thunk) (handler-case (thunk) ((<error> condition: c) (format #f \"~a\" c))))
   (define-class <b> (<object>))
   (define b (make <b>))
   (print (msg (method () (define-slot <b> t type: <integer> init-value: 2.5) (+ (t b) 1))))
   (define-class <c> (<object>))
   (define c (make <c>))
   (print (msg (method () (define-slot <c> u type: <integer> init-function: (method () \"str\"))
                          (+ (u c) 1))))"
  "\"2.5 is not an instance of {the class <integer>}\"
\"\\\"str\\\" is not an instance of {the class <integer>}\"
")
 ;; shallow-copy copies collections (an array with its own elements) and
 ;; instances of any class, and signals an error for anything else.
 (shallow-copy-kinds
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <pt> (<object>) (x init-keyword: x:))
(print (try (method () (shallow-copy 5))))
(print (try (method () (shallow-copy car))))
(print (try (method () (shallow-copy 'sym))))
(print (try (method () (shallow-copy #\\a))))
(print (try (method () (shallow-copy #t))))
(print (try (method () (shallow-copy <pt>))))
(print (try (method () (shallow-copy (singleton 3)))))
(print (try (method () (bind ((p (make <pt> x: 1)) (q (shallow-copy p))) (list (id? p q) (x q))))))
(print (try (method () (shallow-copy '()))))
(print (try (method () (shallow-copy '(1 2)))))
(print (try (method () (shallow-copy \"ab\"))))
(print (try (method () (shallow-copy (range from: 1 size: 2)))))
(print (try (method () (bind ((t (make <table>))) (set! (element t 'a) 1) (shallow-copy t)))))
(print (try (method () (bind ((a (make <array> dimensions: '(2 2) fill: 0)) (b (shallow-copy a))) (set! (aref b 0 0) 9) (list a b (id? a b))))))
(print (try (method () (bind ((c (make <simple-error> format-string: \"x\")) (d (shallow-copy c))) (list (id? c d) (condition-format-string d))))))
(define-class <coll> (<explicit-key-collection>) (n init-keyword: n:))
(print (try (method () (bind ((c (make <coll> n: 3))) (n (shallow-copy c))))))"
  "\"ERR: shallow-copy: cannot copy: 5\"
\"ERR: shallow-copy: cannot copy: {method car}\"
\"ERR: shallow-copy: cannot copy: sym\"
\"ERR: shallow-copy: cannot copy: #\\\\a\"
\"ERR: shallow-copy: cannot copy: #t\"
\"ERR: shallow-copy: cannot copy: {the class <pt>}\"
\"ERR: shallow-copy: cannot copy: {singleton 3}\"
(#f 1)
()
(1 2)
\"ab\"
(1 2)
{table a => 1}
({<array> 0 0 0 0} {<array> 9 0 0 0} #f)
(#f \"x\")
3
")

 ;; Too many arguments to a generic function is an error of the count
 ;; before any method is looked for, unless it takes #rest or #key; a
 ;; generic function made by make honours rest?: and key?:.
 (generic-argument-count
  "(define-method kind (f)
     (handler-case (begin (f) 'ok)
       ((<error> condition: c)
        (if (subsequence-position (format #f \"~a\" c) \"wrong number of arguments\")
            'count
            'other))))
   (define-method f4 ((x <integer>)) x)
   (define-generic-function g2 (x #rest r))
   (define-method g2 ((x <integer>) #rest r) r)
   (define h (make <generic-function> required: 1 rest?: #t))
   (define h2 (make <generic-function> required: 1))
   (define h3 (make <generic-function> required: 1 key?: #t))
   (print (map (method (f) (kind f))
               (list (method () (f4 1 2)) (method () (f4)) (method () (f4 'a))
                     (method () (g2 1 2 3)) (method () (h 1 2 3)) (method () (h))
                     (method () (h2 1 2)) (method () (h3 1 k: 2)))))"
  "(count count other ok other count count other)
")
 ;; An error message that names something with a long name holds all of it.
 (long-names-in-errors
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"~a\" c))))
(define-class <s> (<object>) syyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyy)
(print (size (try (method () (syyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyy (make <s>))))))
(define v (method () wwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwwww))
(print (size (try v)))"
  "329
337
")
 ;; No applicable method: the message names the generic function, with no
 ;; format arguments (user manual, chapter 11).
 (no-applicable-method-message
  "(define-method f ((x <integer>)) x)
(print (handler-case (f \"s\") ((<error> condition: c) (list (condition-format-string c) (condition-format-arguments c)))))"
  "(\"no applicable method for f\" ())
")
 ;; <, = and > answer #t or #f whatever true value a program's binary< or
 ;; binary= answers (chapter 9).
 (comparisons-answer-booleans
  "(define-class <v> (<object>) (n init-keyword: n:))
(define-method binary< ((a <v>) (b <v>)) (if (binary< (n a) (n b)) 'yes #f))
(define-method binary= ((a <v>) (b <v>)) (if (binary= (n a) (n b)) 'same #f))
(define v1 (make <v> n: 1))
(define v2 (make <v> n: 2))
(print (list (< v1 v2) (= v1 v1) (> v2 v1) (< v1 v2 v2) (<= v1 v2) (< 1 2) (= 3 3)))"
  "(#t #t #t #f #t #t #t)
")
 ;; A definition of (setter x) answers the name (setter x) (chapters 4 and 6).
 (setter-definition-value
  "(print (define (setter ee) 3))
(print (define-method (setter ff) (v x) v))
(print (define-generic-function (setter gg) (v x)))
(print (define-class <c> (<object>) (s setter: (setter s))))"
  "(setter ee)
(setter ff)
(setter gg)
<c>
")
 ;; A virtual slot's getter and setter take one argument and two before
 ;; they have methods (chapter 6).
 (virtual-slot-arity
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <c> (<object>) (v allocation: virtual))
(print (function-arguments v))
(print (function-arguments (setter v)))
(print (try (method () (v 1))))"
  "1
2
\"ERR: no applicable method for v\"
")
 ;; A slot inherited from two superclasses must have one definition, or
 ;; the class must define it (chapter 6, "Redefining Slots").
 (inherited-slot-clash
  "(define-class <a> (<object>) (s init-value: 1))
(define-class <b> (<object>) (s init-value: 2))
(define-class <ab> (<a> <b>))
(print (s (make <ab>)))"
  ""
  :error "<ab> inherits two different definitions of the slot s, from <a> and <b>")
 ;; The same definitions -- options whose values are id?, a slot inherited
 ;; along two paths from one class, or overridden on one of them -- are
 ;; one; the definitions are compared when the class is defined.
 (inherited-slot-agreement
  "(define-class <a> (<object>) (s init-value: 1.5 type: <real>))
(define-class <b> (<object>) (s init-value: 1.5 type: <real>))
(define-class <ab> (<a> <b>))
(print (s (make <ab>)))
(define-class <base> (<object>) (t init-value: 'x))
(define-class <l> (<base>))
(define-class <r> (<base>))
(define-class <lr> (<l> <r>))
(print (t (make <lr>)))
(define-class <r2> (<base>) (t init-value: 'y))
(define-class <lr2> (<l> <r2>))
(print (t (make <lr2>)))
(define-class <l2> (<base>) (t init-value: 'z))
(define-class <l2r> (<l2> <r>))
(print (t (make <l2r>)))
(define-class <l2b> (<l2> <base>))
(print (t (make <l2b>)))
(define-method three () 3)
(define-class <c> (<object>) (u init-value: (three)))
(define-class <d> (<object>) (u init-value: (+ 1 2)))
(define-class <cd> (<c> <d>))
(print (u (make <cd>)))
(define-class <e> (<object>) (w init-value: (list 1)))
(define-class <f> (<object>) (w init-value: (list 1)))
(print 'before)
(define-class <ef> (<e> <f>))
(print 'after)"
  "1.5
x
y
z
z
3
before
"
  :error "<ef> inherits two different definitions of the slot w, from <e> and <f>")
 ;; make-read-only only forbids changes, and hides nothing; seal hides a
 ;; class's superclasses and slots, and a sealed class cannot be subclassed
 ;; (chapter 11).
 (sealed-and-read-only-classes
  "(define-class <a> (<object>) (s init-value: 1))
(define-class <r> (<a>))
(make-read-only <r>)
(print (all-superclasses <r>))
(print (direct-superclasses <r>))
(print (size (slot-descriptors <r>)))
(define-class <q> (<a>))
(seal <q>)
(print (all-superclasses <q>))
(print (direct-superclasses <q>))
(print (size (slot-descriptors <q>)))
(print (slot-descriptor (make <q>) s))
(seal <a>)
(define-class <c> (<a>))
(print 'subclassed)"
  "({the class <r>} {the class <a>} {the class <object>})
({the class <a>})
1
()
()
0
{slot s}
"
  :error "<a> is sealed: it cannot be subclassed")
 ;; So do initialize's method on <object> and do-handlers' default test.
 (predefined-method-specializers
  "(define-class <x> (<object>))
(define m (last (sorted-applicable-methods initialize (make <x>))))
(print (list (method-specializers m) (find-method initialize (list <object>))
             (applicable-method? m) (applicable-method? m 1)))
(print (bind ((a b c (function-arguments m))) (list a b c)))
(print m)
(define t #f)
(handler-bind (<error> (method (c n) 1))
  (do-handlers (method (type test function description) (set! t test))))
(print (list (method-specializers t) (applicable-method? t) (applicable-method? t 1)))
(print (bind ((a b c (function-arguments t))) (list a b c)))"
  "(({the class <object>}) {a method on initialize} #f #t)
(1 #t #f)
{a method on initialize}
(({the class <object>}) #f #t)
(1 #f #f)
")
 ;; A method's specializers are one for each required argument, <object>
 ;; where none is given, and applicable-method? asks for enough arguments
 ;; (chapter 10).
 (unspecialized-method-specializers
  "(print (method-specializers (method (x y) x)))
(print (method-specializers car))
(print (applicable-method? car 5))
(print (applicable-method? car '(1)))
(print (applicable-method? (method (x) x)))
(print (applicable-method? (method (x) x) 1))
(print (applicable-method? (method (#rest r) r)))
(print (method-specializers apply))
(print (applicable-method? apply car))
(print (applicable-method? apply 5))"
  "({the class <object>} {the class <object>})
({the class <list>})
#f
#t
#f
#t
#t
({the class <function>})
#t
#f
")
 ;; applicable-method? of a program's generic function asks its methods'
 ;; specializers, in a program that uses no other method reflection
 ;; (Bugs06 C9): the user manual's own example among them.
 (applicable-method-of-a-generic
  "(define-method kind ((x <number>)) 'number)
(define-method kind ((x <integer>)) 'integer)
(define-method kind ((x (singleton 5))) 'five)
(print (applicable-method? kind 1/2))
(print (applicable-method? kind \"x\"))
(define-method foo ((x <integer>)) x)
(define-method foo ((x <string>)) x)
(print (applicable-method? foo 'a))
(print (list (applicable-method? foo 1) (applicable-method? foo \"s\") (applicable-method? kind 5)))"
  "#t
#f
#f
(#t #t #t)
")
 ;; An instance made before define-slot added a slot has it, initialized
 ;; as make would have, by every way of reading it (chapter 6: no program
 ;; sees an instance without the slot).
 (define-slot-on-earlier-instances
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <pt> (<object>) x)
(define early (make <pt>))
(define early2 (make <pt>))
(define early3 (make <pt>))
(define-slot <pt> z init-value: 7)
(define-slot <pt> w init-function: (method () (list 'fresh)))
(define-slot <pt> v)
(print (slot-initialized? early z))
(print (try (method () (slot-value early (slot-descriptor early z)))))
(print (slot-value early2 (slot-descriptor early2 w)))
(print (slot-initialized? early3 w))
(print (w early3))
(print (slot-initialized? early v))
(print (try (method () (slot-value early (slot-descriptor early v)))))"
  "#t
7
(fresh)
#t
(fresh)
#f
\"ERR: slot-value: the slot is not initialized: {instance of <pt>}\"
")
 ;; A slot define-slot adds to one object -- an instance, a symbol, an
 ;; integer -- has a descriptor for that object alone (chapter 11).
 (slots-of-one-object
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <pt> (<object>) (x init-value: 0))
(define p1 (make <pt>))
(define p2 (make <pt>))
(define-slot (singleton p1) color init-value: 'red)
(define sd (slot-descriptor p1 color))
(print sd)
(print (slot-descriptor p2 color))
(print (slot-value p1 sd))
(set! (slot-value p1 sd) 'blue)
(print (color p1))
(print (slot-initialized? p1 color))
(define-slot (singleton 'sym) mood init-value: 'calm)
(define sd2 (slot-descriptor 'sym mood))
(print sd2)
(print (slot-value 'sym sd2))
(print (slot-initialized? 'sym mood))
(print (slot-descriptor 'other mood))
(define-slot (singleton 42) tag init-value: 'answer)
(print (slot-value 42 (slot-descriptor 42 tag)))
(print (try (method () (slot-value p2 sd))))
(print (try (method () (slot-value 'other sd2))))"
  "{slot color}
#f
red
blue
#t
{slot mood}
calm
#t
#f
answer
\"ERR: slot-value: the object does not have the slot: {instance of <pt>}\"
\"ERR: slot-value: the object does not have the slot: other\"
")
 ;; next-method is a method, of #rest alone (chapter 10: every function is a
 ;; generic function or a method).
 (next-method-is-a-method
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-method g ((x <object>)) 'base)
(define-method g ((x <integer>))
  (print (instance? next-method <method>))
  (print (instance? next-method <function>))
  (print (try (method () (method-specializers next-method))))
  (print (try (method () (list (function-arguments next-method)))))
  (print (try (method () (applicable-method? next-method 1))))
  (print next-method)
  (print (object-class next-method))
  (next-method))
(print (g 1))"
  "#t
#t
()
(0)
#t
{an anonymous method}
{the class <method>}
base
")
 ;; A slot specification's faults are worded alike in both (chapter 6
 ;; gives the options).
 (slot-option-unknown
  "(define-class <c> (<object>) (s foo: 1))
(print 'x)"
  ""
  :compile-error "slot: unknown option foo:")
 (slot-setter-not-a-name
  "(define-class <c> (<object>) (s setter: 5))
(print 'x)"
  ""
  :compile-error "slot setter: 5 is not a variable name")
 (slot-allocation-unknown
  "(define-class <c> (<object>) (s allocation: foo))
(print 'x)"
  ""
  :compile-error "slot s: allocation: must be one of the symbols instance, class, each-subclass, constant and virtual, not foo")
 ;; A superclass that is a constant is never a class.
 (superclass-not-a-class
  "(define-class <c> (5))
(print 'x)"
  ""
  :compile-error "not a class: 5")
 ;; Nor is a singleton, worded alike (Bugs07 B18)
 (superclass-a-singleton
  "(define-class <c> ((singleton 3)))
(print 'x)"
  ""
  :compile-error "not a class: {singleton 3}")
 ;; Chapter 6: required-init-keyword: is like init-keyword:, so init-keyword
 ;; answers it (chapter 11).
 (init-keyword-of-required-slot
  "(define-class <p> (<object>) (y required-init-keyword: y:) (z init-keyword: z:) (w init-value: 1))
(print (map init-keyword (slot-descriptors <p>)))"
  "#(y: z: #f)
")
 ;; make <generic-function> takes a symbol (or #f) as its debug-name:.
 (generic-function-debug-name-not-a-symbol
  "(print (make <generic-function> required: 1 debug-name: 'foo))
(make <generic-function> required: 1 debug-name: \"foo\")"
  "{the generic function foo}
"
  :error "make: debug-name: must be a symbol: \"foo\"")
 ;; Both answer the methods in definition order; a redefined method moves
 ;; to the end.
 (generic-function-methods-order
  "(define-generic-function g (x))
(define-method g ((x <integer>)) 1)
(define-method g ((x <string>)) 2)
(define-method g ((x <symbol>)) 3)
(define-method g ((x <integer>)) 4)
(print (map (method (m) (first (method-specializers m))) (generic-function-methods g)))
(print (g 1))"
  "({the class <string>} {the class <symbol>} {the class <integer>})
4
")
 ;; Chapter 10: with too few sample arguments no method is applicable.
 (sorted-applicable-methods-few-arguments
  "(define-generic-function h (x y))
(define-method h ((x <integer>) (y <integer>)) 1)
(print (sorted-applicable-methods h 3))
(print (sorted-applicable-methods h))
(print (size (sorted-applicable-methods h 3 4)))"
  "()
()
1
")
 ;; The reflective functions of chapter 10 say what is wrong with their
 ;; arguments; find-method takes a list.
 (reflection-argument-checks
  "(define-macro try (e)
  `(print (handler-case ,e
            ((<error> condition: c)
             (apply format #f (condition-format-string c) (condition-format-arguments c))))))
(define-generic-function g (x))
(define-method g ((x <string>)) x)
(try (find-method g (list <string>)))
(try (find-method g (vector <string>)))
(try (find-method 5 '()))
(try (generic-function-methods 5))
(try (sorted-applicable-methods 5))
(try (method-specializers 5))
(try (function-arguments 5))
(try (applicable-method? 5))"
  "{a method on g}
\"not a list: #({the class <string>})\"
\"not a generic function: 5\"
\"not a generic function: 5\"
\"not a generic function: 5\"
\"not a method: 5\"
\"function-arguments: not a function: 5\"
\"not a function: 5\"
")
 ;; A definition takes effect when it is evaluated: a generic called before
 ;; its first define-method has no value, and a second define-method with
 ;; the same specializers replaces the first when it runs.
 (definitions-in-program-order
  "(define-method try (f)
  (handler-case (f)
    ((<error> condition: c)
     (apply format #f (condition-format-string c) (condition-format-arguments c)))))
(print (try (method () (double 10))))
(define-method double ((thing <number>)) (+ thing thing))
(define-method z () 'first)
(print (z))
(define-method z () 'second)
(print (z))
(print (try (method () (v))))
(define v (method () 1))"
  "\"the variable double@dylan-user has no value\"
first
second
\"the variable v@dylan-user has no value\"
")
 ;; Each method is added when its define-method runs: until then dispatch,
 ;; next-method and generic-function-methods do not see it.
 (methods-attached-when-run
  "(define-method try (f)
  (handler-case (f)
    ((<error> condition: c)
     (apply format #f (condition-format-string c) (condition-format-arguments c)))))
(define-method g ((x <integer>)) 'int)
(print (try (method () (g \"s\"))))
(define-method g ((x <string>)) 'str)
(print (g \"s\"))
(print (size (generic-function-methods g)))
(define-method h ((x <number>)) (list 'num))
(define-method h ((x <integer>)) (list 'int1 (next-method)))
(print (h 1))
(define-method h ((x <integer>)) (list 'int2 (next-method)))
(print (h 1))
(print (map (method (m) (first (method-specializers m))) (generic-function-methods h)))
(define-class <c> (<object>))
(print (try (method () (c-print (make <c>)))))
(define-method c-print (x) (format #f \"~s\" x))
(print (try (method () (c-print (make <c>)))))
(define-method print-object ((x <c>) s e) (display \"{a c}\" stream: s))
(print (try (method () (c-print (make <c>)))))
(define-method fib (n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(print (fib 20))
(define-method outer () (define-method inner () 'inner) 'outer)
(print (try (method () (inner))))
(print (outer))
(print (inner))"
  "\"no applicable method for g\"
str
2
(int1 (num))
(int2 (num))
({the class <number>} {the class <integer>})
\"the variable c-print@dylan-user has no value\"
\"{instance of <c>}\"
\"{a c}\"
6765
\"the variable inner@dylan-user has no value\"
outer
inner
")
 ;; A generic function accepts the keywords of the applicable methods
 ;; attached when it is called, and those its define-generic-function
 ;; names once that has run (chapter 6): not those of a method not yet
 ;; added or already replaced.
 (keywords-of-attached-methods
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-method k5 (a #key y) (list 'obj y))
(print (list 1 (try (method () (k5 1 x: 3)))))
(define-method k5 ((a <integer>) #key x) (list 'int x))
(print (list 2 (try (method () (k5 1 x: 3)))))
(define-method z3 ((x <integer>) #key a) (list 'a a))
(define-method z3 ((x <integer>) #key b) (list 'b b))
(print (list 3 (try (method () (z3 1 a: 3)))))
(define-method gr2 (a #rest r) r)
(print (list 4 (try (method () (gr2 1 2 3)))))
(define-method gr2 ((a <integer>) #key k) (list 'int k))
(print (list 5 (try (method () (gr2 1 2 3))) (try (method () (gr2 'x 2 3)))))
(define-method lk (x #rest r) r)
(print (list 6 (try (method () (lk 1 2)))))
(define-generic-function lk (x #key a))
(print (list 7 (try (method () (lk 1 2))) (try (method () (lk 1 a: 2))) (try (method () (lk 1 b: 2)))))
(define-method zz (#rest r) r)
(print (list 8 (try (method () (zz 1 2 3)))))
(define-method zz (#key q) q)
(print (list 9 (try (method () (zz 1 2 3))) (try (method () (zz q: 5)))))
(define-method h ((x <integer>) #key a) a)
(print (list 10 (try (method () (h 1 b: 2)))))
(define-method h ((x <number>) #key b) b)
(print (list 11 (try (method () (h 1 b: 2)))))
(define-method rp (a #key x) (list 'k x))
(define-method rp (a #rest r) (list 'r r))
(print (list 12 (try (method () (rp 1 2 3)))))
(define-method dorep () (define-method rq (a #key y) (list 'y y)))
(define-method rq (a #key x) (list 'x x))
(print (list 13 (try (method () (rq 1 x: 3)))))
(dorep)
(print (list 14 (try (method () (rq 1 x: 3))) (try (method () (rq 1 y: 3)))))
(define-generic-function kz (a #key))
(define-method kz (a #key) a)
(print (list 15 (try (method () (kz 1 q: 2))) (try (method () (kz 1 2)))))
(define-method kz ((a <integer>) #key q) (list 'q q))
(print (list 16 (try (method () (kz 1 q: 2))) (try (method () (kz 'a q: 2)))))"
  "(1 \"ERR: keyword argument not accepted: x:\")
(2 (int 3))
(3 \"ERR: keyword argument not accepted: a:\")
(4 (2 3))
(5 \"ERR: the arguments after the required ones are not keyword/value pairs\" (2 3))
(6 (2))
(7 \"ERR: the arguments after the required ones are not keyword/value pairs\" (a: 2) (b: 2))
(8 (1 2 3))
(9 \"ERR: the arguments after the required ones are not keyword/value pairs\" 5)
(10 \"ERR: keyword argument not accepted: b:\")
(11 #f)
(12 (r (2 3)))
(13 (x 3))
(14 \"ERR: keyword argument not accepted: x:\" (y 3))
(15 \"ERR: keyword argument not accepted: q:\" \"ERR: the arguments after the required ones are not keyword/value pairs\")
(16 (q 2) \"ERR: keyword argument not accepted: q:\")
")
 ;; A class, its slot accessors and a define-generic-function have no value
 ;; until their definition is evaluated.
 (classes-defined-when-run
  "(define-method try (f)
  (handler-case (f)
    ((<error> condition: c)
     (apply format #f (condition-format-string c) (condition-format-arguments c)))))
(print (try (method () <c>)))
(print (try (method () (make <c>))))
(print (try (method () (x 1))))
(define-class <c> (<object>) (x init-value: 1))
(print (x (make <c>)))
(print (try (method () g)))
(define-generic-function g (a))
(print g)"
  "\"the variable <c>@dylan-user has no value\"
\"the variable <c>@dylan-user has no value\"
\"the variable x@dylan-user has no value\"
1
\"the variable g@dylan-user has no value\"
{the generic function g}
")
 ;; A slot's options may name the class being defined.
 (class-names-itself-in-slots
  "(define-method try (f)
  (handler-case (f)
    ((<error> condition: c)
     (apply format #f (condition-format-string c) (condition-format-arguments c)))))
(define-class <a> (<object>) (x init-value: <a>))
(print (x (make <a>)))
(define-class <e> (<object>) (y init-function: (method () <e>)))
(print (y (make <e>)))
(print (try (method () (begin (print <d>) (define-class <d> (<object>))))))"
  "{the class <a>}
{the class <e>}
\"the variable <d>@dylan-user has no value\"
")
 ;; Chapter 5: only define-class and define-generic-function make read-only
 ;; variables.  A define-method variable and the library's functions can
 ;; be assigned, and a call reads the variable when it runs; define-method
 ;; on a variable holding a function that is not generic is an error.
 (set-of-method-variable
  "(define-method try (f)
  (handler-case (f)
    ((<error> condition: c)
     (apply format #f (condition-format-string c) (condition-format-arguments c)))))
(define-method f (x) x)
(define-method call-f () (f 1))
(print (f 1))
(set! f (method (x) 2))
(print (f 1))
(print (call-f))
(print (try (method () (define-method f ((x <integer>)) 3))))
(define-method g (x) 'g)
(define-method h (x) 'h)
(set! f g)
(print (f 1))
(define-generic-function dg (x))
(define old-setter (setter element))
(define old-car car)
(define old-plus +)
(print (setter element))
(print (try (method () (set! (setter element) (method (v i x) (list 'set i x))))))
(print (try (method () (set! (element (vector 1 2) 0) 5))))
(print (try (method () (set! car cdr))))
(print (try (method () (car '(1 2)))))
(print (try (method () (set! + -))))
(print (try (method () (+ 5 2))))
(set! (setter element) old-setter)
(set! car old-car)
(set! + old-plus)
(print (list (car '(1 2)) (+ 5 2) (bind ((v (vector 1 2))) (set! (element v 0) 5) v)))"
  "1
2
2
\"f is defined both as a variable and as a generic function\"
g
{the generic function (setter element)}
{an anonymous method}
5
{method cdr}
(2)
{method -}
3
(1 7 #(5 2))
")
 ;; The library's functions assigned and restored; the library's own calls
 ;; are unaffected.
 (set-of-library-variable
  "(define-method try (f)
  (handler-case (f)
    ((<error> condition: c)
     (apply format #f (condition-format-string c) (condition-format-arguments c)))))
(define-method keep (name f) (print (try (method () (bind ((old (f))) (list name old))))))
(print (try (method () (bind ((old element)) (set! element 5) (set! element old) 'element-ok))))
(print (try (method () (bind ((old make)) (set! make 5) (set! make old) 'make-ok))))
(print (try (method () (bind ((old signal)) (set! signal 5) (set! signal old) 'signal-ok))))
(print (try (method () (bind ((old +)) (set! + -) (bind ((r (list (+ 5 2) (reduce1 + '(1 2 3))))) (set! + old) r)))))
(print (try (method () (bind ((old +)) (set! + -) (bind ((r (list (+ 5 2) (reduce1 + '(1 2 3))))) (set! + old) r)))))
(print (try (method () (bind ((old car)) (set! car cdr) (bind ((r (list (car (quote (1 2))) (first (quote (1 2)))))) (set! car old) r)))))"
  "element-ok
make-ok
signal-ok
(3 -4)
(3 -4)
((2) 1)
")
 ;; Chapter 7: a predefined function's variable may be assigned, (setter
 ;; element) among them, and the program's calls see the new value -- the
 ;; inline fast paths as well -- while the library's own functions, >, map
 ;; and for-each's iteration among them, keep the library's.
 (assign-predefined
  "(define old+ +) (define old< <) (define old-element element)
   (define old-modulo modulo) (define old-binary< binary<)
   (define old-initial-state initial-state)
   (define v (vector 1 2 3))
   (define calls '())
   (define old-element-setter (setter element))
   (set! (setter element)
         (method (coll key val) (set! calls (cons key calls)) (old-element-setter coll key val)))
   (set! (element v 0) 'x)
   (print (list v calls))
   (set! + -)
   (print (+ 5 3))
   (set! < (method (a b) 'less))
   (print (< 1 2))
   (set! element (method (c k #key default) (list 'element k)))
   (print (element v 1))
   (set! modulo (method (a b) 'mod))
   (print (modulo 7 2))
   (set! binary< (method (a b) #t))
   (print (> 1 2))
   (set! initial-state (method (c) #f))
   (print (map (method (x) x) '(1 2 3)))
   (for-each ((x v)) () (print x))
   ;; Put them back, for the programs after this one
   (set! + old+) (set! < old<) (set! element old-element)
   (set! (setter element) old-element-setter) (set! modulo old-modulo)
   (set! binary< old-binary<) (set! initial-state old-initial-state)
   (print (list (+ 5 3) (< 2 1) (element v 1) (modulo 7 2) (> 1 2) (map (method (x) x) '(1 2))))"
  "(#(x 2 3) (0))
2
less
(element 1)
mod
#f
(1 2 3)
x
2
3
(8 #f 2 1 #f (1 2))
")
 ;; A call inside a method reads the variable too, so an assignment changes
 ;; the calls that follow it, even recursive ones; the old function still
 ;; works through another variable.
 (calls-after-set
  "(define-method try (f)
  (handler-case (f)
    ((<error> condition: c)
     (apply format #f (condition-format-string c) (condition-format-arguments c)))))
(print (try (method () (set! h 1))))
(define-method h () 1)
(define-method f (x) (if (> x 0) (f (- x 1)) 'done))
(print (f 3))
(set! f (method (x) 'other))
(print (f 3))
(define-method count-down (x) (if (> x 0) (count-down (- x 1)) 'done))
(define-method user () (count-down 2))
(print (user))
(set! count-down (method (x) (list 'replaced x)))
(print (user))
(define-method size ((x <integer>)) 'int-size)
(print (list (size 5) (size '(1 2))))
(bind ((old size))
  (set! size (method (x) 'replaced))
  (print (list (size 5) (size '(1 2))))
  (set! size old))
(print (list (size 5) (size '(1 2))))
(define-method g ((x <integer>)) 'int)
(define-method g ((x <string>)) 'str)
(define saved g)
(set! g (method (x) 'any))
(print (list (g 1) (saved 1) (saved \"s\")))
(set! g saved)
(print (list (g 1) (g \"s\")))
(print (try (method () (g 1.5))))"
  "\"the variable h@dylan-user has no value\"
done
other
done
(replaced 2)
(int-size 2)
(replaced replaced)
(int-size 2)
(any int str)
(int str)
\"no applicable method for g\"
")
 ;; Chapter 6: a generic function may be declared again with the same
 ;; parameters; a declaration that differs is an error when it runs.
 (generic-declared-again
  "(define-method try (f)
  (handler-case (f)
    ((<error> condition: c)
     (apply format #f (condition-format-string c) (condition-format-arguments c)))))
(define-generic-function g (x #key a))
(define-method g ((x <integer>) #key a) (list 'int a))
(print (define-generic-function g (x #key a)))
(print (g 1 a: 3))
(print (try (method () (define-generic-function g (x y)))))
(print (try (method () (define-generic-function g (x #rest r)))))
(print (try (method () (define-generic-function g (x #key b)))))
(print (g 1 a: 4))
(define-method h (x) x)
(print (define-generic-function h (x)))
(print (try (method () (define-generic-function h (x y)))))
(define-generic-function (setter foo) (v x))
(define-generic-function (setter foo) (v x))
(print (try (method () (define-generic-function (setter foo) (v)))))
(define-method nested () (define-generic-function q (a b)) 'ok)
(define-generic-function q (a b))
(print (nested))"
  "g
(int 3)
\"define-generic-function: g is inconsistent with the existing generic function\"
\"define-generic-function: g is inconsistent with the existing generic function\"
\"define-generic-function: g is inconsistent with the existing generic function\"
(int 4)
h
\"define-generic-function: h is inconsistent with the existing generic function\"
\"define-generic-function: (setter foo) is inconsistent with the existing generic function\"
ok
")
 ;; Chapter 6: define-method makes a method as method does, so one inside
 ;; a method closes over its locals; each time it runs it makes a new one,
 ;; which replaces the last.
 (methods-close-over-locals
  "(define-method make-adder (n)
  (define-method adder (x) (+ x n))
  'made)
(print (make-adder 10))
(print (adder 1))
(print (make-adder 20))
(print (adder 1))
(define-method counter-maker ()
  (bind ((count 0))
    (define-method tick () (set! count (+ count 1)) count)
    'ok))
(counter-maker)
(print (list (tick) (tick)))
(counter-maker)
(print (tick))
(define-method spec-maker (c)
  (define-method sp ((x <integer>)) (list 'int c))
  (define-method sp ((x <string>)) (list 'str c)))
(spec-maker 1)
(print (list (sp 5) (sp \"s\")))
(spec-maker 2)
(print (list (sp 5) (sp \"s\")))"
  "made
11
made
21
(1 2)
1
((int 1) (str 1))
((int 2) (str 2))
")
 ;; Such methods have no value before their definition runs, are found
 ;; by reflection, are called as values, and take part in next-method.
 (method-closures-reflect
  "(define-method try (f)
  (handler-case (f)
    ((<error> condition: c)
     (format #f \"~a\" c))))
(print (try (method () (adder 1))))
(define-method make-adder (n)
  (define-method adder ((x <integer>)) (+ x n))
  'made)
(make-adder 1) (make-adder 2) (make-adder 3)
(print (size (generic-function-methods adder)))
(define m (first (generic-function-methods adder)))
(print (list (m 10) (method-specializers m)))
(print m)
(print (try (method () (m \"s\"))))
(define-method r ((x <number>)) (list 'num x))
(define-method layer (tag)
  (define-method r ((x <integer>)) (list tag (next-method))))
(layer 'a)
(print (r 1))
(layer 'b)
(print (r 1))
(define-method r ((x <integer>)) (list 'top (next-method)))
(print (r 1))
(layer 'c)
(print (r 1))
(print (map (method (m) (first (method-specializers m))) (generic-function-methods r)))
(define-method two-levels (a)
  (bind ((f (method (b) (define-method tl (c) (list a b c)) 'ok)))
    (f 2)))
(two-levels 1)
(print (tl 3))
(define-method keep-next (k)
  (define-method kn ((x <integer>)) (bind ((nm next-method)) (list k (nm))))
  (define-method kn ((x <number>)) (list 'num k)))
(keep-next 7)
(print (kn 1))
(define-method gc-churn (i) (define-method churn (x) (list i x)) (make <vector> size: 1000))
(for ((i 0 (+ i 1))) ((= i 2000)) (gc-churn i))
(print (churn 'z))"
  "\"the variable adder@dylan-user has no value\"
1
(13 ({the class <integer>}))
{a method on adder}
\"\\\"s\\\" is not an instance of {the class <integer>}\"
(a (num 1))
(b (num 1))
(top (num 1))
(c (num 1))
({the class <number>} {the class <integer>})
(1 2 3)
(7 (num 7))
(1999 z)
")
 ;; Chapter 6: a define-slot on a class takes effect when it runs, as the
 ;; interpreter's does: slot-descriptors lists the slot only then.
 (define-slot-when-run
  "(define-method try (thunk)
  (handler-case (thunk)
    ((<error> condition: c) (format #t \"error: ~a~%\" (condition-format-string c)))))
(define-class <pt> (<object>) (x init-value: 1))
(define p (make <pt>))
(print (size (slot-descriptors <pt>)))
(print (map slot-getter (slot-descriptors <pt>)))
(try (method () (print (weight p))))
(try (method () (print (slot-initialized? p weight))))
(define-slot <pt> weight init-value: 10)
(print (size (slot-descriptors <pt>)))
(print (weight p))
(define q (make <pt>))
(print (weight q))
(set! (weight p) 5)
(print (weight p))"
  "1
#({the generic function x})
error: the variable weight@dylan-user has no value
error: the variable weight@dylan-user has no value
2
10
10
5
")
 ;; The instances made before a define-slot runs are given its initial
 ;; value when it runs; until then make takes no init-keyword of it, and a
 ;; define-slot that never runs adds nothing.
 (define-slot-existing-instances
  "(define-method try (thunk)
  (handler-case (thunk)
    ((<error> condition: c) (format #t \"error: ~a~%\" (condition-format-string c)))))
(define-class <pt> (<object>) (x init-value: 1))
(define-class <sub> (<pt>))
(define p (make <pt>))
(print 'made-p)
(try (method () (make <pt> w: 3)))
(define-slot <pt> weight init-function: (method () (print 'init) 10))
(print 'defined)
(print (weight p))
(define q (make <pt>))
(print (weight q))
(define-slot <pt> wk init-keyword: w: init-value: 0)
(print (wk (make <pt> w: 3)))
(print (wk p))
(print (size (slot-descriptors <sub>)))
(define s (make <sub>))
(print (weight s))
(define-method never () (define-slot <pt> ghost init-value: 0))
(print (size (slot-descriptors <pt>)))"
  "made-p
error: keyword argument not accepted: ~s
init
defined
10
init
10
init
3
0
3
init
10
3
")
 ;; A subclass's instances made before a define-slot on its superclass
 ;; runs are given the slot then too, after the class's own.
 (define-slot-subclass-instances
  "(define-method try (thunk)
  (handler-case (thunk)
    ((<error> condition: c) (format #t \"error: ~a~%\" (condition-format-string c)))))
(define-class <pt> (<object>) (x init-value: 1))
(define-class <sub> (<pt>))
(define s (make <sub>))
(define p (make <pt>))
(define n 0)
(define-slot <pt> weight init-function: (method () (set! n (+ n 1)) n))
(print n)
(try (method () (print (weight s))))
(print (weight p))
(print (slot-initialized? p weight))
(print n)
(try (method () (make <pt> zz: 3)))"
  "2
2
1
#t
2
error: keyword argument not accepted: ~s
")
 ;; A define-slot puts its slot in the place of one with the same getter,
 ;; or after the rest, in the class and in the subclasses defined so far
 ;; that lack one; a class defined later inherits the slots as they are.
 (define-slot-order
  "(define-class <a> (<object>) (g init-value: 1) (h init-value: 2))
(define-class <b> (<a>) (k init-value: 3))
(define-method names (c) (map slot-getter (slot-descriptors c)))
(print (names <b>))
(define-slot <b> g init-value: 10)
(print (names <b>))
(print (g (make <b>)))
(define-slot <a> m init-value: 5)
(print (names <a>))
(print (names <b>))
(define-class <c> (<b>))
(print (names <c>))"
  "#({the generic function g} {the generic function h} {the generic function k})
#({the generic function g} {the generic function h} {the generic function k})
10
#({the generic function g} {the generic function h} {the generic function m})
#({the generic function g} {the generic function h} {the generic function k} {the generic function m})
#({the generic function g} {the generic function h} {the generic function k} {the generic function m})
")
 ;; define-slot when it runs: the instances given the slot newest first,
 ;; the class's then its subclasses' breadth first; a redefinition gives
 ;; the new initial value to the class's instances and to those of each
 ;; subclass that inherits the slot; required init-keywords, slot-initialized?,
 ;; class and each-subclass slots; one run twice.
 (define-slot-when-run-details
  "(define-method try (thunk)
  (handler-case (thunk)
    ((<error> condition: c) (format #t \"error: ~a~%\" (condition-format-string c)))))
(define-method names (c) (map slot-getter (slot-descriptors c)))
(define n 0)
(define-method next () (set! n (+ n 1)) n)
(define-class <a> (<object>) (g init-function: next init-keyword: g:))
(define-class <b> (<a>))
(define-class <c> (<a>))
(define-class <d> (<b>))
(define a1 (make <a>))
(define b1 (make <b>))
(define c1 (make <c>))
(define d1 (make <d>))
(define a2 (make <a>))
(print (map g (list a1 b1 c1 d1 a2)))
(define-slot <a> h init-function: next)
(print (map h (list a1 b1 c1 d1 a2)))
(print (names <d>))
(define-slot <b> g init-function: next init-keyword: g:)
(print (map g (list a1 b1 c1 d1 a2)))
(print (names <d>))
(define-slot <a> r required-init-keyword: r:)
(try (method () (make <c>)))
(print (r (make <c> r: 7)))
(try (method () (print (r c1))))
(print (slot-initialized? c1 r))
(print (slot-initialized? c1 h))
(print (slot-getter (slot-descriptor d1 g)))
(print (id? (slot-descriptor d1 g) (slot-descriptor b1 g)))
(define-slot <c> shared allocation: class init-value: 'sh)
(print (shared c1))
(define-slot <a> each allocation: each-subclass init-value: 5)
(set! (each b1) 6)
(print (list (each a1) (each b1) (each d1) (each c1)))
(define-class <e> (<d>) (k init-value: 'k))
(print (names <e>))
(define e1 (make <e> g: 'given r: 1))
(print (list (g e1) (h e1) (k e1) (r e1)))
(define-method again (v) (define-slot <c> twice init-value: v))
(again 1)
(print (twice c1))
(set! (twice c1) 'changed)
(again 2)
(print (twice c1))
(print (names <c>))
(print n)"
  "(1 2 3 4 5)
(7 9 8 10 6)
#({the generic function g} {the generic function h})
(1 11 3 12 5)
#({the generic function g} {the generic function h})
error: make: the required init-keyword is missing: ~s
7
error: the slot r is not initialized
#f
#t
{the generic function g}
#t
sh
(5 6 5 5)
#({the generic function g} {the generic function h} {the generic function r} {the generic function each} {the generic function k})
(given 15 k 1)
1
2
#({the generic function g} {the generic function h} {the generic function r} {the generic function shared} {the generic function each} {the generic function twice})
15
")
 ;; make checks the required init-keywords before initializing any slot,
 ;; and the keywords nothing takes after; define-slot with multiple
 ;; inheritance.
 (make-checks-in-order
  "(define-method try (thunk)
  (handler-case (thunk)
    ((<error> condition: c) (format #t \"error: ~a~%\" (condition-format-string c)))))
(define-method names (c) (map slot-getter (slot-descriptors c)))
(define n 0)
(define-method next () (set! n (+ n 1)) n)
(define-class <p> (<object>) (u init-function: next) (v required-init-keyword: v:))
(try (method () (make <p> zz: 1 v: 2)))
(print n)
(try (method () (make <p>)))
(print n)
(try (method () (make <p> v:)))
(try (method () (make <p> 3 4)))
(print n)
(define-class <m1> (<object>) (a init-value: 1))
(define-class <m2> (<object>) (b init-value: 2) (a init-value: 1))
(define-class <mm> (<m1> <m2>) (c init-value: 3))
(print (names <mm>))
(define-slot <m2> d init-function: next)
(define-slot <m1> e init-function: next)
(print (names <mm>))
(define x (make <mm>))
(print (list (a x) (b x) (c x) (d x) (e x)))
(define-class <q> (<object>) (w init-function: next))
(define-method initialize ((q <q>) #rest keys) (print 'init))
(make <q> anything: 1)
(print n)"
  "error: keyword argument not accepted: ~s
1
error: make: the required init-keyword is missing: ~s
1
error: the arguments after the required ones are not keyword/value pairs
error: the arguments after the required ones are not keyword/value pairs
1
#({the generic function a} {the generic function b} {the generic function c})
#({the generic function a} {the generic function b} {the generic function c} {the generic function d} {the generic function e})
(1 2 3 2 3)
init
4
")
 ;; An init function that makes a call of five or more arguments reuses the
 ;; thread's argument area; make still checks its own keywords, there
 ;; from the fifth argument on, for a class with define-slot or without.
 (make-keywords-after-init-functions
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <point> (<object>)
  (x init-keyword: x: init-value: 0) (y init-keyword: y: init-value: 0)
  (z init-keyword: z: init-value: 0))
(define-class <body> (<object>)
  (origin init-function: (method () (make <point> x: 0 y: 0 z: 0)))
  (mass init-keyword: mass:) (name init-keyword: name:) (tag init-keyword: tag:))
(print (try (method () (name (make <body> mass: 1 name: 'earth tag: 3)))))
(print (try (method () (name (make <body> mass: 1 name: 'earth x: 3)))))
(define-class <body2> (<object>)
  (origin init-function: (method () (make <point> x: 0 y: 0 z: 0)))
  (mass init-keyword: mass:) (name init-keyword: name:) (z init-keyword: z:))
(print (try (method () (name (make <body2> mass: 1 name: 'earth bogus: 3)))))
(define nums '(1 2 3 4 5 6 7 8))
(define-class <body3> (<object>)
  (origin init-function: (method () (apply list nums)))
  (mass init-keyword: mass:) (name init-keyword: name:) (tag init-keyword: tag:))
(print (try (method () (name (make <body3> mass: 1 name: 'earth tag: 3)))))
(define-class <body4> (<body>))
(define-slot <body4> extra init-function: (method () (make <point> x: 1 y: 2 z: 3)))
(print (try (method () (name (make <body4> mass: 1 name: 'moon tag: 3)))))
(print (try (method () (name (make <body4> mass: 1 name: 'moon x: 3)))))"
  "earth
\"ERR: keyword argument not accepted: x:\"
\"ERR: keyword argument not accepted: bogus:\"
earth
moon
\"ERR: keyword argument not accepted: x:\"
")
 ;; An inherited slot has one descriptor in every class that has it; slot-getter
 ;; and slot-setter answer #f for a slot of a sealed class (chapter 11).
 (slot-descriptor-identity
  "(define-class <a> (<object>) (x init-value: 1))
(define-class <b> (<a>) (y init-value: 2))
(define-class <c> (<object>) (z init-value: 3))
(define-class <d> (<c> <b>))
(define-method first-desc (c) (first (slot-descriptors c)))
(print (id? (slot-descriptor (make <b>) x) (slot-descriptor (make <a>) x)))
(print (id? (slot-descriptor (make <d>) x) (slot-descriptor (make <a>) x)))
(print (id? (first-desc <b>) (first-desc <a>)))
(print (id? (slot-descriptor (make <d>) x) (slot-descriptor (make <d>) x)))
(print (id? (slot-descriptor (make <d>) z) (slot-descriptor (make <c>) z)))
(print (slot-value (make <d>) (slot-descriptor (make <a>) x)))
(print (slot-value (make <d>) (slot-descriptor (make <b>) y)))
(define-class <e> (<simple-error>))
(print (id? (first-desc <e>) (first-desc <simple-error>)))
(define-generic-function w (o))
(define-generic-function (setter w) (o v))
(define-slot <a> w init-value: 9)
(print (id? (slot-descriptor (make <d>) w) (slot-descriptor (make <a>) w)))
(define t (make <table>))
(set! (element t (slot-descriptor (make <a>) x)) 'found)
(print (element t (slot-descriptor (make <d>) x) default: 'missing))
(define da (slot-descriptor (make <b>) y))
(define dx (slot-descriptor (make <a>) x))
(seal <b>)
(print (slot-getter da))
(print (slot-getter dx))
(print (slot-descriptor (make <b>) x))
(define-class <k> (<object>) (kk allocation: constant init-value: 4))
(print (slot-setter (slot-descriptor (make <k>) kk)))
(define-class <m> (<object>) (mm init-value: 1))
(define-class <n> (<m>) (nn init-value: 2))
(define dm (slot-descriptor (make <n>) mm))
(seal <n>)
(print (slot-getter dm))
(print (slot-getter (slot-descriptor (make <n>) nn)))
(print (slot-setter (slot-descriptor (make <n>) nn)))
(print (slot-value (make <n>) dm))
(print (id? dm (slot-descriptor (make <m>) mm)))
(print (map slot-getter (slot-descriptors <simple-error>)))"
  "#t
#t
#t
#t
#t
1
2
#t
#t
found
#f
{the generic function x}
{slot x}
#f
{the generic function mm}
#f
#f
1
#t
#({the generic function condition-format-string} {the generic function condition-format-arguments})
")
 ;; A slot option is computed after the class's variable has its value
 ;; (chapter 6), so it may use the class; and before the slot is added to
 ;; an instance.
 (slot-options-use-their-class
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <me> (<object>) (nxt init-value: (list <me>)))
(print (nxt (make <me>)))
(define-class <s1> (<object>) (v type: (singleton <s1>) init-keyword: v:))
(print (try (method () (v (make <s1> v: <s1>)))))
(print (try (method () (v (make <s1> v: 5)))))
(define-class <b> (<object>) (k init-value: (begin (print 'computing) (list 'k <b>))))
(print 'made)
(print (k (make <b>)))
(define-class <d> (<b>) (k init-value: (list <d> (size (slot-descriptors <d>)))))
(print (k (make <d>)))
(define-class <e> (<object>) (each allocation: class init-value: (list 'e <e>)))
(print (each (make <e>)))
(print (init-value (first (slot-descriptors <me>))))"
  "({the class <me>})
{the class <s1>}
\"ERR: 5 is not an instance of {singleton {the class <s1>}}\"
computing
made
(k {the class <b>})
({the class <d>} 1)
(e {the class <e>})
({the class <me>})
")
 ;; A slot descriptor of a sealed class prints with its slot's name, though
 ;; slot-getter answers #f for it (chapter 11).
 (sealed-slot-descriptor-prints
  "(define-class <a> (<object>) (x init-value: 1))
(define-class <s> (<object>) (y getter: gy init-value: 1))
(seal <a>)
(seal <s>)
(print (slot-descriptor (make <a>) x))
(print (slot-descriptor (make <s>) gy))
(print (slot-getter (slot-descriptor (make <a>) x)))
(print (format #f \"~a\" (slot-descriptor (make <a>) x)))"
  "{slot x}
{slot gy}
#f
\"{slot x}\"
")
 ;; A variable may be defined by define and by define-method, define-class or
 ;; define-slot, and assigned, in either order, until a define-generic-function
 ;; makes it read-only; each definition checks, when it runs, what it holds
 ;; (chapters 4, 5 and 6).
 (generic-and-variable-definitions
  "(define-method z () 1)
(print (z))
(define z 2)
(print z)
(define-class <a> (<object>) (x init-value: 5))
(define p (make <a>))
(print (x p))
(define x 1)
(print x)
(set! x (method (o) 7))
(print (x p))
(define-method (setter w) (o v) v)
(define (setter w) 4)
(print (setter w))
(define-method h () 1)
(define f (method () (h)))
(print (f))
(set! h (method () 2))
(print (f))
(define h (method () 3))
(print (f))
(define-generic-function g (a))
(define-method g ((a <integer>)) (* a 2))
(print (g 4))
(define t1 (method () (set! g 1)))
(print (handler-case (t1) ((<error> condition: c) (condition-format-string c))))
(print (g 6))"
  "1
2
5
1
7
4
1
2
3
8
\"g holds a class or generic function and cannot be assigned\"
12
")
 (define-then-define-generic-function
  "(print 'start)
(define y 1)
(define-generic-function y (a))
(print 'done)"
  "start
"
  :error "y is defined both as a variable and as a generic function")
 (define-generic-function-then-define
  "(print 'start)
(define-generic-function y (a))
(define y 1)
(print 'done)"
  "start
"
  :error "y holds a class or generic function and cannot be assigned")
 (set-before-define-generic-function
  "(print 'start)
(define-method h () 1)
(set! h 3)
(print h)
(define-generic-function h ())
(print 'done)"
  "start
3
"
  :error "h is defined both as a variable and as a generic function")
 ;; A method not congruent with its generic function, or not accepting its keys,
 ;; is an error when its define-method runs, and is not added; a
 ;; define-generic-function after define-methods takes over their generic
 ;; function if they are congruent with it (chapter 6).
 (congruence-checked-when-run
  "(define-method k (a) (list 'one a))
(define try (method (f) (handler-case (f) ((<error> condition: c) (condition-format-string c)))))
(print (try (method () (define-method k (a b) b) 'no)))
(print (k 1))
(define-method k ((a <integer>)) (list 'int a))
(print (k 1))
(print (k \"s\"))
(define-method j (a #rest r) (list a r))
(define-generic-function j (a #key x))
(print (j 1 x: 2))
(define-method j ((a <integer>) #key x) (list 'int a x))
(print (j 1 x: 3))
(print (try (method () (define-method j ((a <string>) #key y) 'bad))))
(print (j \"s\" x: 4))
(print (size (generic-function-methods j)))
(print (size (generic-function-methods k)))"
  "\"the parameter list of a method of k is not congruent with its generic function\"
(one 1)
(int 1)
(one \"s\")
(1 (x: 2))
(int 1 3)
\"a method of j does not accept the keys its generic function names: x:\"
(\"s\" (x: 4))
2
2
")
 ;; A slot's getter or setter not congruent with its generic function is an
 ;; error when its define-class runs ...
 (accessor-congruence-when-run
  "(define-generic-function z (o))
(define-class <c> (<object>) (z init-value: 3) (w init-value: 4 setter: #f))
(print (z (make <c>)))
(define-method w ((s <string>)) s)
(print (list (w (make <c>)) (w \"s\")))
(define-method v (o p) p)
(define-class <d> (<object>) (v))"
  "3
(4 \"s\")
"
  :error "the parameter list of a method of v is not congruent with its generic function")
 ;; ... and a slot fixes the parameter list a later define-generic-function
 ;; must be consistent with (chapter 6).
 (declaration-after-accessor
  "(define-class <a> (<object>) (x init-value: 1))
(define-generic-function x (o))
(print (x (make <a>)))
(define-class <b> (<object>) (y init-value: 2))
(define try (method (f) (handler-case (f) ((<error> condition: c) (condition-format-string c)))))
(define-generic-function y (o #key k))"
  "1
"
  :error "define-generic-function: y is inconsistent with the existing generic function")
 ;; Chapter 6: a define-generic-function of a variable the program imports
 ;; from the library checks the library's generic function when it runs.
 (generic-redeclared-from-library
  "(print (define-generic-function size (c)))
(print (size (list 1 2)))
(print (define-generic-function element (c k #key default)))
(print (handler-case (begin (define-generic-function size (c d)) 'no) ((<error> condition: e) (condition-format-string e))))
(print (handler-case (begin (define-generic-function element (c k)) 'no) ((<error> condition: e) (condition-format-string e))))
(print (handler-case (begin (define-generic-function car (c)) 'no) ((<error> condition: e) (condition-format-string e))))"
  "size
2
element
\"define-generic-function: size is inconsistent with the existing generic function\"
\"define-generic-function: element is inconsistent with the existing generic function\"
\"car is defined both as a variable and as a generic function\"
")
 ;; ... and of another module's, which stays read-only.
 (generic-redeclared-from-module
  "(define-module lib (use dylan) (export area))
(define-generic-function area (shape))
(define-method area ((s <integer>)) (* s s))
(define-module app (use dylan) (use lib))
(print (define-generic-function area (shape)))
(define-method area ((s <string>)) (size s))
(print (list (area 3) (area \"abcd\")))
(print (handler-case (begin (define-generic-function area (a b)) 'no) ((<error> condition: e) (condition-format-string e))))
(print (handler-case (begin (set! area 3) 'no) ((<error> condition: e) (condition-format-string e))))"
  "area
(9 4)
\"define-generic-function: area is inconsistent with the existing generic function\"
\"area holds a class or generic function and cannot be assigned\"
")
 ;; It creates no variable, so the library's stays assignable as before.
 (generic-redeclared-library-assignable
  "(define-generic-function size (c))
(print (handler-case (begin (set! size size) (quote assigned)) ((<error> condition: e) (condition-format-string e))))"
  "assigned
")
 ;; Chapter 10: function-arguments gives what define-generic-function
 ;; declares: #rest, and #key alone as an empty sequence.
 (function-arguments-declared-rest
  "(define-generic-function g1 (c #key))
(define-generic-function g2 (c #rest r))
(define-generic-function g3 (c #rest r #key))
(define-generic-function g4 (c #key a))
(do (method (f) (bind ((r rest keys (function-arguments f))) (print (list r rest keys)))) (list g1 g2 g3 g4 make))
(print (handler-case (begin (define-generic-function make (c #rest r)) (quote ok)) ((<error> condition: e) (condition-format-string e))))
(print (handler-case (begin (define-generic-function make (c #rest r #key)) (quote ok)) ((<error> condition: e) (condition-format-string e))))"
  "(1 #f ())
(1 #t #f)
(1 #t ())
(1 #f (a:))
(1 #t #f)
ok
\"define-generic-function: make is inconsistent with the existing generic function\"
")
 ;; Chapter 6: define-method adds its method to the generic function its
 ;; variable holds when it runs, which define or set! may have made another
 ;; one, a generic function make made among them.
 (define-method-on-another-generic
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-generic-function g (x))
(define-method g ((x <integer>)) 'g-int)
(define-method f (x) 'f)
(set! f g)
(define-method f ((x <string>)) 'f-string)
(print (list (g \"a\") (g 1) (f \"b\")))
(define-generic-function h (x y))
(set! f h)
(print (try (method () (define-method f ((x <string>)) 'bad))))
(define-generic-function k (x #key a))
(set! f k)
(print (try (method () (define-method f ((x <string>) #key b) 'bad))))
(set! f 3)
(print (try (method () (define-method f ((x <string>)) 'bad))))
(set! f (make <generic-function> required: 1))
(define-method f ((x <integer>)) 'made)
(print (f 3))"
  "(f-string g-int f-string)
\"ERR: the parameter list of a method of h is not congruent with its generic function\"
\"ERR: a method of k does not accept the keys its generic function names: a:\"
\"ERR: f is defined both as a variable and as a generic function\"
made
")
 ;; The keys a method does not accept are all named, however long the
 ;; message (Bugs07 C12)
 (missing-keys-message-whole
  "(define-macro gen20 ()
  `(define-generic-function g (x #key ,@(map (method (i) (as <symbol> (format #f \"key-number-~a-with-a-rather-long-name\" i)))
                                          (range from: 10 size: 20)))))
(gen20)
(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"~a\" c))))
(define msg (try (method () (define-method g ((x <object>) #key other) x))))
(print (size msg))
(print msg)"
  "846
\"a method of g does not accept the keys its generic function names: key-number-10-with-a-rather-long-name: key-number-11-with-a-rather-long-name: key-number-12-with-a-rather-long-name: key-number-13-with-a-rather-long-name: key-number-14-with-a-rather-long-name: key-number-15-with-a-rather-long-name: key-number-16-with-a-rather-long-name: key-number-17-with-a-rather-long-name: key-number-18-with-a-rather-long-name: key-number-19-with-a-rather-long-name: key-number-20-with-a-rather-long-name: key-number-21-with-a-rather-long-name: key-number-22-with-a-rather-long-name: key-number-23-with-a-rather-long-name: key-number-24-with-a-rather-long-name: key-number-25-with-a-rather-long-name: key-number-26-with-a-rather-long-name: key-number-27-with-a-rather-long-name: key-number-28-with-a-rather-long-name: key-number-29-with-a-rather-long-name:\"
")
 ;; A generic function make makes chooses the methods define-method gives
 ;; it when it is called, as the compiler's own do.
 (define-method-on-made-generic
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define f (make <generic-function> required: 1 debug-name: 'made))
(define-method f ((x <integer>)) (list 'int x (next-method)))
(define-method f ((x <number>)) (list 'num x))
(define-method f ((x <string>)) (list 'str x))
(print (list (f 3) (f 2.5) (f \"s\")))
(print (try (method () (f 'sym))))
(print (try (method () (f 1 2))))
(define-method f ((x <string>)) (list 'str2 x))
(print (f \"s\"))
(print (size (generic-function-methods f)))
(print (try (method () (define-method f ((x <string>) y) 'bad))))
(define g (make <generic-function> required: 1))
(print (try (method () (define-method g (x #key a) 'bad))))
(define h (make <generic-function> required: 1 key?: #t))
(define-method h (x #key a) (list 'a a))
(define-method h ((x <integer>) #key b) (list 'b b (next-method)))
(print (h 1 b: 2))
(print (try (method () (h 'x b: 2))))
(print f)
(print (first (generic-function-methods f)))"
  "((int 3 (num 3)) (num 2.5) (str \"s\"))
\"ERR: no applicable method for made\"
\"ERR: wrong number of arguments (2)\"
(str2 \"s\")
3
\"ERR: the parameter list of a method of made is not congruent with its generic function\"
\"ERR: the parameter list of a method of an anonymous generic function is not congruent with its generic function\"
(b 2 (a #f))
\"ERR: keyword argument not accepted: b:\"
{the generic function made}
{a method on made}
")
 ;; Through an alias: next-method, closures, a variable a parameter set, and
 ;; define-generic-function of a variable holding another generic function.
 (define-method-on-alias
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-generic-function g (x))
(define-method g ((x <object>)) (list 'g-obj x))
(define-method g ((x <integer>)) (list 'g-int x))
(define f g)
(define-method f ((x <integer>)) (list 'f-int x (next-method)))
(print (g 3))
(define make-adder
  (method (n) (define-method f ((x <string>)) (list 'f-str x n (next-method)))))
(make-adder 10)
(print (g \"a\"))
(make-adder 20)
(print (g \"a\"))
(print (size (generic-function-methods g)))
(define install (method (gf) (set! f gf)))
(define-generic-function k (a))
(install k)
(define-method f ((x <symbol>)) (list 'k-sym x))
(print (k 'z))
(print (try (method () (g 'z))))
(print (try (method () (set! f 5))))
(print (try (method () (define-generic-function f (x)))))
(print (try (method () (define-generic-function f (x y)))))"
  "(f-int 3 (g-obj 3))
(f-str \"a\" 10 (g-obj \"a\"))
(f-str \"a\" 20 (g-obj \"a\"))
3
(k-sym z)
(g-obj z)
5
\"ERR: f is defined both as a variable and as a generic function\"
\"ERR: f is defined both as a variable and as a generic function\"
")
 ;; Chapter 6: a slot's getter and setter are added, as define-method's
 ;; methods are, to the generic functions their variables hold.
 (slot-accessor-on-another-generic
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-generic-function label (x))
(define-method label ((x <integer>)) 'int)
(define tag label)
(define-generic-function (setter label) (x v))
(define (setter tag) (setter label))
(define-class <box> (<object>) (tag init-value: 'boxed))
(define b (make <box>))
(print (list (label b) (label 3) (tag b)))
(set! (tag b) 'new)
(print (label b))
(define-generic-function two (x y))
(define name two)
(print (try (method () (define-class <c> (<object>) name))))
(define made (make <generic-function> required: 1))
(define size-of made)
(define-class <d> (<object>) (size-of init-value: 7))
(print (made (make <d>)))"
  "(boxed int boxed)
new
\"ERR: the parameter list of a method of two is not congruent with its generic function\"
7
")
 ;; A generic function make makes, given a getter and methods that call
 ;; next-method; one of its methods called as a value has no next method.
 (made-generic-with-slot-and-methods
  "(define made (make <generic-function> required: 1 debug-name: 'made))
(define size-of made)
(define-class <d> (<object>) (size-of init-value: 7))
(define-class <e> (<d>))
(define-method made ((x <e>)) (list 'e (next-method)))
(print (made (make <e>)))
(define-method made ((x <object>)) (list 'obj (next-method)))
(define-method made ((x <integer>)) (list 'int (next-method)))
(print (handler-case (made 3) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define m (find-method made (list <integer>)))
(print (handler-case (m 4) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (made (make <d>)))
(print (map (method (m) (size (method-specializers m))) (generic-function-methods made)))"
  "(e 7)
\"ERR: not a function: #f\"
\"ERR: not a function: #f\"
7
(1 1 1 1)
")
 ;; A define-method that refers to local variables, at top level and in a
 ;; method, called directly after it ran and from its own code: the call
 ;; finds the closure its definition made.
 (closure-method-calls
  "(bind ((count 0)) (define-method bump () (set! count (+ count 1)) count))
(bump)
(print (bump))
(define-method mk (n) (define-method h (x) (if (= x 0) n (h (- x 1)))))
(mk 7)
(print (h 3))
(mk 9)
(print (h 2))"
  "2
7
9
")
 ;; A definition in an arm of an if, a when, an and, a case, or after a
 ;; bind-exit's exit, takes effect only if it runs (chapter 6).
 (definitions-that-may-not-run
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define flag #f)
(define-method g ((x <string>)) 'str)
(when flag (define-method g ((x <integer>)) (* x 2)))
(print (try (method () (g 21))))
(if flag (define-class <x> (<object>)) #f)
(define-method f () <x>)
(print (try f))
(and flag (define-generic-function k (x)))
(print (try (method () k)))
(bind-exit (done) (done 1) (define-method g ((x <symbol>)) 'sym))
(print (try (method () (g 'a))))
(case 2 ((1) (define v 1)) (else: #f))
(print (try (method () v)))
(define flag2 #t)
(when flag2 (define-method g ((x <character>)) 'char))
(print (g #\\a))"
  "\"ERR: no applicable method for g\"
\"ERR: the variable <x>@dylan-user has no value\"
\"ERR: the variable k@dylan-user has no value\"
\"ERR: no applicable method for g\"
\"ERR: the variable v@dylan-user has no value\"
char
")
 ;; A define-slot's getter and setter are methods of their generic
 ;; functions only once it runs: the define-class's slot is read until
 ;; then, and a declared generic function has no method.
 (define-slot-accessors-when-run
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <a> (<object>) (y init-value: 10))
(define a (make <a>))
(print (try (method () (y a))))
(define-slot <a> y allocation: constant init-value: 33)
(print (try (method () (y a))))
(define-generic-function extra (x))
(define-generic-function (setter extra) (x v))
(define-method get-extra ((p <a>)) (extra p))
(define-method set-extra ((p <a>) v) (set! (extra p) v))
(print (try (method () (get-extra a))))
(print (try (method () (set-extra a 3))))
(define-slot <a> extra init-value: 5)
(print (list (get-extra a) (set-extra a 3) (get-extra a)))"
  "10
33
\"ERR: no applicable method for extra\"
\"ERR: no applicable method for (setter extra)\"
(5 3 3)
")
 ;; The instances made before a define-slot, in a method, that may run
 ;; any time, are given its initial value each time it runs; those of a
 ;; define-slot in a top-level when that does not run are not kept.
 (define-slot-early-instances
  "(define-class <p> (<object>) (a init-value: 0))
(define-class <q> (<p>) (c init-value: 3))
(define keep (make <stretchy-vector>))
(for ((i 0 (+ i 1))) ((= i 20000))
  (bind ((p (if (even? i) (make <p>) (make <q>))))
    (when (= 0 (modulo i 100)) (add! keep p))))
(define-method add-it (v) (define-slot <p> extra init-value: v))
(add-it 7)
(print (list (size keep) (every? (method (p) (= (extra p) 7)) keep)))
(for ((i 0 (+ i 1))) ((= i 20000)) (make <q>))
(define late (make <q>))
(add-it 9)
(print (list (extra late) (extra (first keep)) (extra (last keep))))
(define flag #f)
(define p1 (make <p>))
(when flag (define-slot <p> other init-value: 1))
(when (not flag) (define-slot <p> another init-value: 2))
(print (list (another p1) (another (make <q>))))"
  "(200 #t)
(9 9 9)
(2 2)
")
 ;; All instances are given the slot (chapter 6), copies an init function
 ;; makes of one not yet given it too (Bugs08 C26).
 (define-slot-copies-made-meanwhile
  "(define-class <q> (<object>) (qa init-keyword: qa:))
(define q1 (make <q> qa: 1))
(define q2 (make <q> qa: 2))
(define copies '())
(define-slot <q> qb init-function: (method () (set! copies (cons (shallow-copy q1) copies)) (size copies)))
(print (every? (method (c) (slot-initialized? c qb)) copies))
(print (list (slot-initialized? q1 qb) (slot-initialized? q2 qb)))"
  "#t
(#t #t)
")
 ;; A generic function's parameter list is its first definition's to run
 ;; (chapter 6).  Definitions in a method or a branch run later than the
 ;; form they are in, if at all: where their order still decides which are
 ;; errors, a compiled program, whose generic function has its parameter
 ;; list when compiled, refuses them.
 (congruence-in-known-order
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"~a\" c))))
(define-method setup () (define-method k ((a <integer>)) 'int))
(define-method k (a) 'one)
(setup)
(print (list (k 1) (k \"s\")))
(when (k 1) (define-method h (a) 'h1))
(define-method h ((a <string>)) 'hs)
(print (list (h 1) (h \"s\")))
(define-method j (a) 'j1)
(define-method late () (define-method j (a b) 'j2))
(print (try late))
(print (j 1))"
  "(int one)
(h1 hs)
\"the parameter list of a method of j is not congruent with its generic function\"
j1
")
 (congruence-in-unknown-order
  "(define-method setup () (define-method k (a b) 'two))
(define-method k (a) 'one)
(print (k 1))"
  ""
  :compile-error "the definitions of k are not congruent, and which of them runs first is known only when the program runs"
  :compiler-only t)
 ;; make takes the keywords of the initialize methods its class has when
 ;; it runs (chapter 6): not those of one not yet added, or replaced.
 (make-keywords-when-run
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <b> (<object>))
(print (try (method () (make <b> bar: 1) 'made)))
(define-method initialize ((a <b>) #key bar) (next-method))
(print (try (method () (make <b> bar: 1) 'made)))
(define-method initialize ((a <b>) #key baz) (next-method))
(print (try (method () (make <b> bar: 1) 'made)))
(print (try (method () (make <b> baz: 1) 'made)))
(define-class <c> (<object>) (s init-keyword: s:))
(print (try (method () (make <c> s: 1 r: 2) 'made)))
(define-method setup () (define-method initialize ((a <c>) #rest r) (next-method)))
(print (try (method () (make <c> s: 1 r: 2) 'made)))
(setup)
(print (try (method () (make <c> s: 1 r: 2) 'made)))
(define-class <d> (<object>) (p init-value: 0))
(define-method add-it () (define-slot <d> extra init-value: 0))
(print (try (method () (make <d> q: 1) 'made)))
(define-method initialize ((a <d>) #key q) (next-method))
(print (try (method () (make <d> q: 1) 'made)))
(add-it)
(print (try (method () (make <d> q: 1 w: 2) 'made)))
(define-method more () (define-method initialize ((a <d>) #rest r) (next-method)))
(more)
(print (try (method () (make <d> q: 1 w: 2) 'made)))"
  "\"ERR: keyword argument not accepted: bar:\"
made
\"ERR: keyword argument not accepted: bar:\"
made
\"ERR: keyword argument not accepted: r:\"
\"ERR: keyword argument not accepted: r:\"
made
\"ERR: keyword argument not accepted: q:\"
made
\"ERR: keyword argument not accepted: w:\"
made
")
 ;; No slot can be added to a read-only class, nor so to a sealed one
 ;; (chapter 11); to a superclass of one, or to a singleton, it can.
 (define-slot-read-only
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"~a\" c))))
(define-class <q> (<object>) (y init-value: 1))
(make-read-only <q>)
(print (try (method () (define-slot <q> extra init-value: 2) 'added)))
(define-class <r> (<object>) (y init-value: 1))
(seal <r>)
(print (try (method () (define-slot <r> extra2 init-value: 2) 'added)))
(define-class <t> (<object>))
(define-class <u> (<t>))
(make-read-only <u>)
(print (try (method () (define-slot <t> extra4 init-value: 4) 'added)))
(print (extra4 (make <u>)))
(define o (make <r>))
(print (try (method () (define-slot (singleton o) extra5 init-value: 5) (extra5 o))))"
  "\"define-slot: the class is read-only: {the class <q>}\"
\"define-slot: the class is read-only: {the class <r>}\"
added
4
5
")
 ;; A class of the library keeps the slots the library gave it, on which
 ;; its functions rely -- error makes a <simple-error> with format-string:
 ;; -- so a define-slot cannot replace one; it can add a slot, and a
 ;; program's subclass can redefine one (Bugs07 B1).
 (define-slot-replacing-library-slot
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"~a\" c))))
(print (try (method () (define-slot <simple-error> condition-format-string init-value: \"x\") 'done)))
(print (handler-case (error \"oops\") ((<error>) 'caught)))
(print (try (method () (error \"a ~a\" 1))))
(print (try (method () (define-slot <simple-error> extra-thing init-value: 5) 'done)))
(print (extra-thing (make <simple-error> format-string: \"z\")))
(define-class <mine> (<simple-error>))
(print (try (method () (define-slot <mine> condition-format-string init-value: \"mine\" init-keyword: format-string:) 'done)))
(print (condition-format-string (make <mine>)))"
  "\"define-slot: the slot condition-format-string of the library cannot be replaced: {the class <simple-error>}\"
caught
\"a 1\"
done
5
done
\"mine\"
")
 ;; A compiled define-slot on a singleton gives its slot to one object:
 ;; run again for that object it works, for another it is an error.
 (define-slot-singleton-one-object
  "(define-class <a> (<object>))
(define o (make <a>))
(define o2 (make <a>))
(define-method mk (obj v) (define-slot (singleton obj) tagy init-value: v))
(mk o 1)
(print (tagy o))
(mk o 1)
(print (tagy o))
(print (handler-case (begin (mk o2 2) 'ran) ((<error> condition: c) (format #f \"~a\" c))))
(print (tagy o))"
  "1
1
\"define-slot: a compiled program gives the slot tagy to one object only, not also to: {instance of <a>}\"
1
"
  :compiler-only t)
 ;; One define-method run for two generic functions made by make gives
 ;; each a method of its own (chapter 6).
 (made-generics-own-methods
  "(define h1 (make <generic-function> required: 1 debug-name: 'hone))
(define h2 (make <generic-function> required: 1 debug-name: 'htwo))
(define f h1)
(define-method mk () (define-method f ((x <integer>)) 'int))
(mk)
(set! f h2)
(mk)
(print (first (generic-function-methods h1)))
(print (first (generic-function-methods h2)))
(print (id? (first (generic-function-methods h1)) (first (generic-function-methods h2))))
(print (list (h1 1) (h2 2)))
(set! f h1)
(mk)
(print (list (size (generic-function-methods h1)) (h1 3)))"
  "{a method on hone}
{a method on htwo}
#f
(int int)
(1 int)
")
 ;; The condition accessors have only the slot methods of the classes
 ;; that define those slots (chapter 13).
 (condition-accessor-methods
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (map (method (g) (size (generic-function-methods g)))
            (list condition-format-string condition-format-arguments
                  type-error-value type-error-expected-type)))
(print (applicable-method? type-error-value (make <simple-error>)))
(print (try (method () (type-error-value (make <simple-error>)))))"
  "(2 2 1 1)
#f
\"ERR: no applicable method for type-error-value\"
")
 ;; Chapter 6: a slot's type is enforced by its storage, a constant
 ;; slot's value too.
 (constant-slot-type-checked
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <t8> (<object>))
(print (try (method () (define-slot <t8> s8 type: <string> allocation: constant init-value: 3) 'defined)))
(define-slot <t8> s9 type: <string> allocation: constant init-value: \"ok\")
(print (s9 (make <t8>)))
(define-class <t6> (<object>) (s6 type: <integer> allocation: constant init-value: \"c\"))
(print 'not-reached)"
  "\"ERR: 3 is not an instance of {the class <string>}\"
\"ok\"
"
  :error "\"c\" is not an instance of {the class <integer>}")
 ;; A program's assignment to a library variable changes the program's
 ;; calls; the library's own functions keep the library's (chapter 7).
 (program-assigns-library-variables
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define old binary+)
(define-method g (a b) (binary+ a b))
(set! binary+ (method (a b) 'fake+))
(print (+ 1 2))
(print (binary+ 1 2))
(print (g 1 2))
(print (reduce + 0 '(1 2 3)))
(set! binary+ old)
(print (binary+ 1 2))
(define old-inst instance?)
(set! instance? (method (a b) 'my-inst))
(print (instance? 5 <string>))
(print (try (method () (bind (((x <string>) 5)) x))))
(define-class <c> (<object>) (s type: <integer> init-value: 0 init-keyword: s:))
(print (try (method () (s (make <c> s: \"str\")))))
(print (try (method () (check-type 5 <string>))))
(set! instance? old-inst)
(define old= binary=)
(set! binary= (method (a b) #t))
(print (= 1 2))
(print (member? 3 '(1 2)))
(print (binary= 1 2))
(set! binary= old=)
(define oldcar car)
(set! car (method (x) 'my-car))
(print (car '(1 2)))
(print (first '(1 2)))
(print (map car '((1) (2))))
(set! car oldcar)
(define old-size size)
(set! size (method (x) 99))
(print (size '(1 2)))
(print (empty? '(1 2)))
(print (as <vector> '(1 2)))
(set! size old-size)"
  "3
fake+
fake+
6
3
my-inst
\"ERR: 5 is not an instance of {the class <string>}\"
\"ERR: \\\"str\\\" is not an instance of {the class <integer>}\"
\"ERR: 5 is not an instance of {the class <string>}\"
#f
#f
#t
my-car
1
(my-car my-car)
99
#f
#(1 2)
")
 ;; ... (setter element), print-object, error, as and make among them.
 (program-assigns-library-variables-2
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <pt> (<object>) (x init-value: 1 init-keyword: x:))
(define-method binary+ ((a <pt>) (b <pt>)) (make <pt> x: (+ (x a) (x b))))
(print (x (+ (make <pt>) (make <pt> x: 5))))
(define old-se (setter element))
(define trail '())
(set! (setter element) (method (c k v) (set! trail (cons k trail)) (old-se c k v)))
(define v (vector 1 2 3))
(set! (element v 1) 'b)
(print v)
(print trail)
(print (map-into (vector 0 0) (method (x) x) '(7 8)))
(print trail)
(set! (setter element) old-se)
(define old-print-object print-object)
(set! print-object (method (x s) (format s \"XX\")))
(print (list 1 2))
(set! print-object old-print-object)
(define gf binary-)
(set! binary- (method (a b) 'minus))
(print (try (method () (define-method binary- ((a <pt>) b) 'pt-minus) 1)))
(print (- 5 3))
(set! binary- gf)
(print (- 5 3))
(define old-error error)
(set! error (method (#rest a) 'not-an-error))
(print (error \"x\"))
(print (try (method () (car 5))))
(set! error old-error)
(define old-as as)
(set! as (method (c x) 'as!))
(print (as <list> #(1 2)))
(print (map identity #(1 2)))
(print (concatenate '(1) #(2)))
(set! as old-as)
(define old-make make)
(set! make (method (c #rest r) 'made))
(print (make <pt>))
(print (vector 1 2))
(print (try (method () (x (instance? (old-make <pt>) <pt>)))))
(set! make old-make)"
  "6
#(1 b 3)
(1)
#(7 8)
(1)
(1 2)
\"ERR: binary- is defined both as a variable and as a generic function\"
2
2
not-an-error
\"ERR: not a list: 5\"
as!
#(1 2)
(1 2)
made
#(1 2)
\"ERR: no applicable method for x\"
")
 ;; ... and so do the expansions of dotimes, case, bind and for.
 (macros-keep-library-functions
  "(define old< <) (define old+ +) (define old-id? id?) (define old-error error)
(define old-car car) (define old-as as) (define old-apply apply)
(set! < (method (a b) #f))
(set! + (method (a b) 'plus))
(dotimes (i 3) (print i))
(set! id? (method (a b) #t))
(print (case 3 ((1) 'one) ((3) 'three) (else: 'other)))
(set! error (method (#rest a) 'not-an-error))
(print (handler-case (case 9 ((1) 'one)) ((<error> condition: c) 'caught)))
(set! car (method (x) 'car))
(set! as (method (c x) 'as))
(print (bind ((#rest r (values 1 2))) r))
(set! apply (method (#rest a) 'apply))
(print (for ((i 0 (old+ i 1))) ((old< 2 i) 'done)))
(set! < old<) (set! + old+) (set! id? old-id?) (set! error old-error)
(set! car old-car) (set! as old-as) (set! apply old-apply)
(print 'end)"
  "0
1
2
three
caught
(1 2)
done
end
")
 ;; A subclass's slot of the name of an inherited one, by define-class
 ;; or define-slot, respecifies its type, a subclass of the inherited
 ;; type (chapter 6): checked when the definition runs.
 (define-slot-respecify-type
  "(define-class <a> (<object>) (x init-value: 1))
(define-class <b> (<a>))
(define-slot <a> x type: <string> init-value: \"s\" init-keyword: x:)
(define-slot <b> x init-value: 'bx init-keyword: bx:)
(print 'after)"
  ""
  :error "slot x: redefining an inherited slot must respecify its type:")
 (define-slot-type-subclass
  "(define-class <a> (<object>) (x init-value: 1))
(define-class <b> (<a>))
(define-slot <a> x type: <string> init-value: \"s\" init-keyword: x:)
(define-slot <b> x type: <integer> init-value: 3 init-keyword: bx:)
(print 'after)"
  ""
  :error "slot x: the new slot type <integer> is not a subtype of the inherited type <string>")
 (class-slot-respecify-type
  "(define-class <a> (<object>) (x type: <string> init-value: \"s\"))
(define-class <b> (<a>) (x init-value: 'bx))
(print 'after)"
  ""
  :error "slot x: redefining an inherited slot must respecify its type:")
 (class-slot-type-subclass
  "(define-class <a> (<object>) (x type: <string> init-value: \"s\"))
(define-class <b> (<a>) (x type: <integer> init-value: 3))
(print 'after)"
  ""
  :error "slot x: the new slot type <integer> is not a subtype of the inherited type <string>")
 ;; ... the subclass's slot being defined before the inherited one too.
 (define-slot-checks-subclass-slots
  "(define-class <a> (<object>) (x init-value: 1))
(define-class <b> (<a>) (x init-value: 'bx))
(define-slot <a> x type: <string> init-value: \"s\")
(print (x (make <b>)))
(print 'after)"
  ""
  :error "slot x: redefining an inherited slot must respecify its type:")
 ;; A subclass's slot that does respecify the type is accepted, and a
 ;; subclass without its own slot takes the new one.
 (redefined-slot-types-accepted
  "(define-class <a> (<object>) (x type: <string> init-value: \"s\"))
(define-class <b> (<a>) (x type: <string> init-value: \"t\"))
(define-slot <a> x type: <string> init-value: \"u\")
(print (x (make <b>)))
(print (x (make <a>)))
(define-class <p> (<object>) (x init-value: 1))
(define-class <q> (<p>))
(define-class <r> (<q>))
(define-slot <p> x type: <string> init-value: \"s\")
(print (x (make <q>)))
(print (x (make <r>)))
(print (slot-type (slot-descriptor (make <r>) x)))"
  "\"t\"
\"u\"
\"s\"
\"s\"
{the class <string>}
")
 ;; A constant slot has no setter, even when one is named (chapter 6).
 (constant-slot-has-no-setter
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <a> (<object>) (k allocation: constant init-value: 'konst) (k2 allocation: constant init-value: 2 setter: set-k2))
(define a (make <a>))
(print (try (method () (instance? (setter k) <generic-function>))))
(print (try (method () (instance? set-k2 <generic-function>))))
(print (slot-setter (slot-descriptor a k)))
(print (slot-setter (slot-descriptor a k2)))
(print (k a))"
  "\"ERR: the variable (setter k)@dylan-user has no value\"
\"ERR: the variable set-k2@dylan-user has no value\"
#f
#f
konst
")
 ;; Chapter 6: a define-slot that redefines a class's slot replaces it; one
 ;; with no setter, another setter or allocation: constant leaves the class
 ;; and its subclasses no setter method in the old one's generic function.
 ;; A later define-slot with the setter gives it back.
 (define-slot-replaces-setter
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <a> (<object>) (y init-value: 10))
(define-class <b> (<a>))
(define a (make <a>))
(define b (make <b>))
(set! (y a) 11)
(print (y a))
(define-slot <a> y init-value: 33 setter: #f)
(print (try (method () (set! (y a) 12) (y a))))
(print (try (method () (set! (y b) 12) (y b))))
(print (list (y a) (y (make <a>)) (size (generic-function-methods (setter y)))))
(define-class <c> (<object>) (z init-value: 1))
(define c (make <c>))
(define-slot <c> z allocation: constant init-value: 44)
(print (try (method () (set! (z c) 2) (z c))))
(define-slot <c> z init-value: 20 setter: set-z)
(print (list (try (method () (set! (z c) 1) (z c))) (try (method () (set-z c 2) (z c)))))
(define-class <m> (<object>) (u init-value: 1))
(define m (make <m>))
(define-method redo (setter?)
  (if setter? (define-slot <m> u init-value: 7) (define-slot <m> u init-value: 9 setter: #f)))
(print (try (method () (set! (u m) 4) (u m))))
(redo #f)
(print (try (method () (set! (u m) 5) (u m))))
(redo #t)
(print (try (method () (set! (u m) 6) (u m))))"
  "11
\"ERR: no applicable method for (setter y)\"
\"ERR: no applicable method for (setter y)\"
(33 33 0)
\"ERR: no applicable method for (setter z)\"
(\"ERR: no applicable method for (setter z)\" 2)
4
\"ERR: no applicable method for (setter u)\"
6
")
 ;; A define-slot that redefines a class's slot gives it to every instance
 ;; of the class (chapter 6): the subclasses that inherit the slot replaced
 ;; take the new one, their instances made before it too.
 (define-slot-reaches-subclasses
  "(define-method try (f) (handler-case (f) ((<error>) 'error)))
(define-class <a> (<object>) (y init-value: 10))
(define-class <b> (<a>))
(define-class <c> (<b>))
(define b (make <b>))
(define c (make <c>))
(define-slot <a> y init-value: 33)
(print (list (y (make <a>)) (y b) (y (make <b>)) (y c) (y (make <c>))))
(set! (y b) 5)
(print (list (y b) (y c)))
(define-class <p> (<object>) (u init-value: 10))
(define-class <q> (<p>))
(define q (make <q>))
(define-slot <p> u allocation: class init-value: 44)
(print (list (u (make <p>)) (u q) (u (make <q>))))
(set! (u q) 7)
(print (list (u (make <p>)) (u q)))
(define-class <r> (<object>) (v init-value: 10))
(define-class <s> (<r>))
(define s (make <s>))
(define-slot <r> v init-value: 33 setter: #f)
(print (list (v s) (try (method () (set! (v s) 5) (v s)))))
(define-class <t> (<object>) (w init-value: 10))
(define-class <u> (<t>))
(define tu (make <u>))
(define-slot <t> w allocation: virtual)
(define-method w ((x <t>)) 'virtual)
(print (list (w (make <t>)) (w tu) (w (make <u>))))
(define-class <e> (<object>) (k init-value: 10))
(define-class <f> (<e>))
(define-class <g> (<f>) (j init-value: 1))
(define-class <h> (<f>) (k init-value: 70 init-keyword: k:))
(define g (make <g>))
(define-slot <e> k init-value: 33 init-keyword: k:)
(print (list (k g) (k (make <g> k: 4)) (k (make <h>)) (j g)))
(define-slot <f> k init-value: 55 init-keyword: k:)
(print (list (k (make <e>)) (k (make <f>)) (k g) (k (make <g>)) (k (make <h>))))
(define-class <i> (<object>) (n init-value: 10))
(define-class <j> (<i>))
(define ij (make <j>))
(define-slot <i> n type: <integer> init-value: 33)
(print (list (try (method () (set! (n ij) 'x) (n ij))) (init-value (first (slot-descriptors <j>)))))
(define-method again (value) (define-slot <i> n init-value: value))
(again 5)
(print (list (n (make <i>)) (n ij) (n (make <j>))))
(again 6)
(define-class <l> (<j>))
(print (list (n (make <i>)) (n ij) (n (make <j>)) (n (make <l>))))"
  "(33 33 33 33 33)
(5 33)
(44 44 44)
(7 7)
(33 error)
(virtual virtual virtual)
(33 4 70 1)
(33 55 55 55 70)
(error 33)
(5 5 5)
(6 6 6 6)
")
 ;; Chapter 10: no method can be added to a generic function that
 ;; make-read-only has made read-only, by a define-method run later, at
 ;; top level or not; the generic function keeps its methods.
 (read-only-generic-takes-no-methods
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-method f1 (x) 1)
(make-read-only f1)
(define-method later () (define-method f1 ((x <integer>)) 2))
(print (try later))
(print (f1 5))
(define g2 (make <generic-function> required: 1))
(define-method addg2 () (define-method g2 ((x <integer>)) 'int))
(addg2)
(print (g2 5))
(make-read-only g2)
(define-method addg2b () (define-method g2 ((x <string>)) 'str))
(print (try addg2b))
(print (try (method () (g2 \"s\"))))
(print (size (generic-function-methods f1)))
(define-class <p> (<object>))
(define-generic-function describe-it (x))
(define-method describe-it ((x <object>)) 'object)
(make-read-only describe-it)
(define-method add-p () (define-method describe-it ((x <p>)) 'p))
(print (try add-p))
(print (describe-it (make <p>)))
(define-method f1 ((x <string>)) 3)
(print 'not-reached)"
  "\"ERR: the generic function is read-only: {the generic function f1}\"
1
int
\"ERR: the generic function is read-only: {an anonymous generic function}\"
\"ERR: no applicable method for an anonymous generic function\"
1
\"ERR: the generic function is read-only: {the generic function describe-it}\"
object
"
  :error "the generic function is read-only: {the generic function f1}")
 ;; Chapter 6: the default setter is (setter slot-name) when the slot name
 ;; is given, whatever the getter; with no slot name there is none.
 (default-setter-from-slot-name
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <a> (<object>) (foo getter: bar init-value: 1) (getter: gx init-value: 3) (plain init-value: 5))
(define a (make <a>))
(print (try (method () ((setter foo) a 2) (bar a))))
(print (try (method () (set! (gx a) 4) (gx a))))
(print (try (method () (set! (plain a) 6) (plain a))))
(print (map slot-setter (slot-descriptors <a>)))
(define-slot <a> zap getter: zz init-value: 7)
(print (try (method () ((setter zap) a 8) (zz a))))
(define-slot <a> getter: qq init-value: 9)
(print (try (method () (set! (qq a) 10) (qq a))))
(define-slot <a> getter: rr setter: set-rr init-value: 11)
(print (try (method () (set-rr a 12) (rr a))))
(define-class <b> (<a>) (getter: gx init-value: 30))
(print (gx (make <b>)))"
  "2
\"ERR: the variable (setter gx)@dylan-user has no value\"
6
#({the generic function (setter foo)} #f {the generic function (setter plain)})
8
\"ERR: the variable (setter qq)@dylan-user has no value\"
12
30
")
 ;; Chapter 12: make of a program's subclass of <stretchy-vector> or
 ;; <deque> takes size: and fill:, and the functions that copy answer
 ;; instances of the class-for-copy, the subclass itself by default.
 (library-collection-subclasses-copy
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <my-sv> (<stretchy-vector>) (label init-value: 's))
(define-class <my-dq> (<deque>) (label init-value: 'd))
(define-method show (x) (if (instance? x <collection>) (list (object-class x) (as <list> x)) x))
(define sv (make <my-sv>))
(add! sv 1) (add! sv 2) (add! sv 3)
(define dq (make <my-dq>))
(push-last dq 1) (push-last dq 2) (push-last dq 3)
(for-each ((c (list sv dq))) ()
  (print (try (method () (show (make (object-class c) size: 2)))))
  (print (try (method () (show (make (object-class c) size: 2 fill: 'z)))))
  (print (try (method () (show (map (method (x) (* x 10)) c)))))
  (print (try (method () (show (copy-sequence c start: 1)))))
  (print (try (method () (show (reverse c)))))
  (print (try (method () (show (concatenate c '(9))))))
  (print (try (method () (show (add c 0)))))
  (print (try (method () (show (remove c 2)))))
  (print (try (method () (show (choose odd? c)))))
  (print (try (method () (show (sort c test: >)))))
  (print (try (method () (show (shallow-copy c)))))
  (print (try (method () (show (as (object-class c) '(7 8))))))
  (print (try (method () (show (map-as (object-class c) - '(1 2))))))
  (print (try (method () (show (reverse! (shallow-copy c))))))
  (print (try (method () (show (sort! (shallow-copy c) test: >)))))
  (print (try (method () (show (remove! (shallow-copy c) 2)))))
  (print (try (method () (show (fill! (shallow-copy c) 0)))))
  (print (try (method () (show (remove-duplicates c)))))
  (print (try (method () (show (copy-sequence c))))))
(define-class <ldq> (<deque>))
(define-method class-for-copy ((d <ldq>)) <list>)
(define-class <lsv> (<stretchy-vector>))
(define-method class-for-copy ((v <lsv>)) <list>)
(define d (make <ldq>))
(push-last d 'a) (push-last d 'b)
(define v (make <lsv>))
(add! v 'a) (add! v 'b)
(print (try (method () (show (reverse d)))))
(print (try (method () (show (concatenate d '(z))))))
(print (try (method () (show (add v 1)))))
(print (try (method () (show (add-new v 'z)))))
(print (try (method () (show (add-new v 'a)))))
(print (try (method () (show (reverse v)))))
(print (try (method () (show (concatenate v '(z))))))
(print (try (method () (show (map identity d)))))
(print (try (method () (show (copy-sequence v)))))
(define-class <counted> (<stretchy-vector>) (made init-value: 0 init-keyword: made:))
(define-method initialize ((c <counted>) #key extra)
  (next-method)
  (when extra (add! c extra))
  c)
(define c (make <counted> size: 2 fill: 'f made: 7 extra: 'x))
(print (list (made c) (show c)))
(print (try (method () (make <counted> size: -1))))
(print (try (method () (make <counted> bogus: 1))))"
  "({the class <my-sv>} (#f #f))
({the class <my-sv>} (z z))
({the class <my-sv>} (10 20 30))
({the class <my-sv>} (2 3))
({the class <my-sv>} (3 2 1))
({the class <my-sv>} (1 2 3 9))
({the class <my-sv>} (1 2 3 0))
({the class <my-sv>} (1 3))
({the class <my-sv>} (1 3))
({the class <my-sv>} (3 2 1))
({the class <my-sv>} (1 2 3))
({the class <my-sv>} (7 8))
({the class <my-sv>} (-1 -2))
({the class <my-sv>} (3 2 1))
({the class <my-sv>} (3 2 1))
({the class <my-sv>} (1 3))
({the class <my-sv>} (0 0 0))
({the class <my-sv>} (1 2 3))
({the class <my-sv>} (1 2 3))
({the class <my-dq>} (#f #f))
({the class <my-dq>} (z z))
({the class <my-dq>} (10 20 30))
({the class <my-dq>} (2 3))
({the class <my-dq>} (3 2 1))
({the class <my-dq>} (1 2 3 9))
({the class <my-dq>} (0 1 2 3))
({the class <my-dq>} (1 3))
({the class <my-dq>} (1 3))
({the class <my-dq>} (3 2 1))
({the class <my-dq>} (1 2 3))
({the class <my-dq>} (7 8))
({the class <my-dq>} (-1 -2))
({the class <my-dq>} (3 2 1))
({the class <my-dq>} (3 2 1))
({the class <my-dq>} (1 3))
({the class <my-dq>} (0 0 0))
({the class <my-dq>} (1 2 3))
({the class <my-dq>} (1 2 3))
({the class <pair>} (b a))
({the class <pair>} (a b z))
({the class <pair>} (1 a b))
({the class <pair>} (z a b))
({the class <lsv>} (a b))
({the class <pair>} (b a))
({the class <pair>} (a b z))
({the class <pair>} (a b))
({the class <pair>} (a b))
(7 ({the class <counted>} (f f x)))
\"ERR: make: size: must be a non-negative integer: -1\"
\"ERR: keyword argument not accepted: bogus:\"
")
 ;; add of a deque answers a new instance of its class-for-copy (chapter
 ;; 12), which need not be a deque; add-new too.
 (deque-add-other-class-for-copy
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-method show (x) (if (instance? x <collection>) (list (object-class x) (as <list> x)) x))
(define-class <my-dq2> (<deque>))
(define-method class-for-copy ((d <my-dq2>)) <list>)
(define d (make <my-dq2>))
(push d 'a)
(print (try (method () (show (add d 'z)))))
(print (try (method () (show (add-new d 'z)))))
(print (try (method () (show (add-new d 'a)))))
(print (show d))
(define-class <vdq> (<deque>))
(define-method class-for-copy ((d <vdq>)) <stretchy-vector>)
(define v (make <vdq>))
(push-last v 1) (push-last v 2)
(print (try (method () (show (add v 0)))))
(define e (make <deque>))
(push e 'b)
(print (show (add e 'c)))
(print (show (add (make <my-dq2>) 'q)))"
  "({the class <pair>} (z a))
({the class <pair>} (z a))
({the class <my-dq2>} (a))
({the class <my-dq2>} (a))
({the class <stretchy-vector>} (1 2 0))
({the class <deque>} (c b))
({the class <pair>} (q))
")
 ;; shallow-copy of a table is made by make of its class-for-copy
 ;; (chapter 11): a program's subclass copies as itself.
 (table-subclass-shallow-copy
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <my-tb> (<table>) (label init-value: 'm init-keyword: label:))
(define mt (make <my-tb> label: 'orig))
(set! (element mt 'k) 1)
(set! (element mt 'j) 2)
(define c (try (method () (shallow-copy mt))))
(print (object-class c))
(print (list (id? c mt) (label c) (size c) (element c 'k) (element c 'j)))
(set! (element c 'k) 10)
(print (list (element mt 'k) (element c 'k)))
(define t (make <table>))
(set! (element t 1) 'one)
(define tc (shallow-copy t))
(print (list (object-class tc) (element tc 1) (id? tc t)))
(define-class <other-tb> (<table>))
(define-method class-for-copy ((x <other-tb>)) <my-tb>)
(define o (make <other-tb>))
(set! (element o 'a) 'b)
(define oc (shallow-copy o))
(print (list (object-class oc) (element oc 'a) (label oc)))"
  "{the class <my-tb>}
(#f m 2 1 2)
(1 10)
({the class <table>} one #f)
({the class <my-tb>} b m)
")
 ;; slot-descriptors takes a class (chapter 11)
 (slot-descriptors-of-a-class-only
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <p> (<object>) (x init-value: 1))
(print (try (method () (slot-descriptors 5))))
(print (try (method () (slot-descriptors \"abc\"))))
(print (try (method () (slot-descriptors (make <p>)))))
(print (try (method () (slot-descriptors (singleton 3)))))
(print (try (method () (size (slot-descriptors <p>)))))
(print (try (method () (size (slot-descriptors <integer>)))))
(print (try (method () (map slot-descriptors (list <p> 7)))))"
  "\"ERR: no applicable method for slot-descriptors\"
\"ERR: no applicable method for slot-descriptors\"
\"ERR: no applicable method for slot-descriptors\"
\"ERR: no applicable method for slot-descriptors\"
1
0
\"ERR: no applicable method for slot-descriptors\"
")
 ;; make takes keyword/value pairs after the class (chapter 6), for <table>,
 ;; <empty-list> and the abstract classes too.
 (make-of-library-classes-takes-pairs
  "(define-method try (f)
  (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (make <table> 1))))
(print (try (method () (make <table> 1 2 3))))
(print (try (method () (make <empty-list> 1))))
(print (try (method () (make <condition> 1))))
(print (try (method () (make <stream> 1))))
(print (try (method () (make <table> foo: 1))))
(print (try (method () (make <empty-list> a: 1))))
(print (try (method () (make <condition>))))"
  "\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
{table}
()
\"ERR: cannot make an instance of this class: {the class <condition>}\"
")
 ;; initialize's method on <object> (chapter 6: instance #key...) takes
 ;; keyword/value pairs, of any keywords, and answers the instance.
 (default-initialize-takes-pairs
  "(define-method try (f)
  (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <thing> (<object>) (a init-keyword: a: init-value: 0))
(define-method initialize ((x <thing>) #rest r)
  (next-method)
  x)
(print (try (method () (initialize '(1 2) 5))))
(print (try (method () (initialize 5 a: 1 2))))
(print (try (method () (initialize 5))))
(print (try (method () (initialize 5 a: 1))))
(print (try (method () (a (initialize (make <thing>) 7)))))
(print (try (method () (a (initialize (make <thing>) b: 7)))))"
  "\"ERR: the arguments after the required ones are not keyword/value pairs\"
\"ERR: the arguments after the required ones are not keyword/value pairs\"
5
5
\"ERR: the arguments after the required ones are not keyword/value pairs\"
0
")
 ;; A slot's type: is a class or a singleton (chapter 6), checked when the
 ;; define-class or define-slot runs.
 (slot-type-must-be-a-type
  "(define-method try (f)
  (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define t5 5)
(print (try (method () (define-class <c19> (<object>) (s type: t5 init-keyword: s:)) 'defined)))
(print (try (method () (define-class <c20> (<object>) (s type: (singleton 5))) 'defined)))
(print (try (method () (define-class <c21> (<object>) (s type: <integer>)) 'defined)))
(define-class <c22> (<object>))
(print (try (method () (define-slot <c22> q type: t5) 'defined)))"
  "\"ERR: the type of the slot s is not a class or singleton: 5\"
defined
defined
\"ERR: the type of the slot q is not a class or singleton: 5\"
")
 ;; A redefined slot's type is within each inherited slot's type (chapter
 ;; 6): checked when the definition runs, for a type computed then and for
 ;; singletons.
 (slot-type-within-inherited-when-run
  "(define-method try (f)
  (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <a> (<object>) (x type: <string> init-value: \"s\"))
(define-method pick () <integer>)
(define-method pick-ok () <byte-string>)
(print (try (method () (define-class <b> (<a>) (x type: (pick) init-value: 3)) 'defined)))
(print (try (method () (define-class <b2> (<a>) (x type: (pick-ok) init-value: \"t\")) 'defined)))
(print (try (method () (define-class <b3> (<a>) (x type: (singleton 5) init-value: 5)) 'defined)))
(print (try (method () (define-class <b4> (<a>) (x type: (singleton \"u\") init-value: \"u\")) 'defined)))
(define-class <s> (<object>) (y type: (singleton 1) init-value: 1))
(print (try (method () (define-class <s2> (<s>) (y type: (singleton 1) init-value: 1)) 'defined)))
(print (try (method () (define-class <s3> (<s>) (y type: (singleton 2) init-value: 2)) 'defined)))
(print (try (method () (define-class <s4> (<s>) (y type: <integer> init-value: 1)) 'defined)))
(print (try (method () (define-class <s5> (<s>) (y type: (singleton \"a~b\") init-value: \"a~b\")) 'defined)))"
  "\"ERR: slot x: the new slot type <integer> is not a subtype of the inherited type <string>\"
defined
\"ERR: slot x: the new slot type (singleton 5) is not a subtype of the inherited type <string>\"
defined
defined
\"ERR: slot y: the new slot type (singleton 2) is not a subtype of the inherited type (singleton 1)\"
\"ERR: slot y: the new slot type <integer> is not a subtype of the inherited type (singleton 1)\"
\"ERR: slot y: the new slot type (singleton \\\"a~b\\\") is not a subtype of the inherited type (singleton 1)\"
")
 ;; A prefix: the reader maps (a name with @, or beginning ! or dylan/)
 ;; makes the names a program spells with it (chapter 5).
 (prefix-with-names-the-reader-maps
  "module: p1

(define-module p1 (use dylan prefix: \"x@\") (use dylan prefix: \"!\" import: (list)) (use dylan prefix: \"dylan/\" import: (print)))
(x@print (x@list 1 2))
(dylan/print (!list 3 4))"
  "(1 2)
(3 4)
")
 ;; A prefix: put before an imported name the reader maps (x@y, !z) makes
 ;; the name a program spells with the prefix (chapter 5).
 (prefix-before-names-the-reader-maps
  "module: app

(define-module lib (create x@y !z w))
(define-module app (use dylan) (use lib) (use lib prefix: \"p\"))
(define x@y 5)
(define !z 6)
(define w 7)
(print (list px@y p!z pw))"
  "(5 6 7)
")
 ;; A parameter with no specializer and a slot with no type are the dylan
 ;; module's <object>, whatever the module calls it, or a local variable
 ;; is named (Bugs08 L3).
 (unspecialized-in-a-module-without-object
  "module: pre

(define-module pre (use dylan prefix: \"d-\"))
(define-method f (x) (d-list (quote f) x))
(d-print (f 1))
(d-print (handler-case (d-error \"boom\") ((d-<error>) (quote caught))))
(d-print ((method (a b) (d-+ a b)) 1 2))
(bind-methods ((g (y) (d-* y 2))) (d-print (g 4)))
(define-class <pt> (d-<object>) (px init-value: 3) (py init-keyword: py:))
(d-print (d-list (px (d-make <pt> py: 4)) (py (d-make <pt> py: 4))))
(define-slot <pt> pz init-value: 9)
(d-print (pz (d-make <pt>)))"
  "(f 1)
caught
3
8
(3 4)
9
")
 (unspecialized-with-object-excluded
  "module: ex

(define-module ex (use dylan exclude: (<object>)))
(define-method f (x) (list 'f x))
(print (f 1))
(define-class <pt> (<number>) (px init-value: 3))
(print (px (make <pt>)))
(print (bind ((<object> 5)) ((method (x) x) 7)))"
  "(f 1)
3
7
")
 ;; A singleton of a generic function as a specializer (chapter 6's
 ;; slot-initialized? method for a virtual slot): one defined by
 ;; define-generic-function, by define-method or as a slot's getter.
 (singleton-of-a-generic-function
  "(define-generic-function vs (x))
(define-class <v> (<object>) (vs allocation: virtual))
(define-method slot-initialized? ((x <v>) (g (singleton vs))) #f)
(print (slot-initialized? (make <v>) vs))
(define-method only-dm (x) x)
(define-method which ((f (singleton only-dm))) 'only-dm)
(define-method which ((f (singleton vs))) 'vs)
(define-method which ((f <generic-function>)) 'other)
(define-method which (f) 'not-a-generic)
(define-generic-function another (x))
(print (list (which only-dm) (which vs) (which another) (which 5)))
(print (map (method (s) (instance? s <singleton>)) (method-specializers (find-method which (list (singleton vs))))))
(define-class <w> (<object>) (wg init-value: 3))
(define-method which ((f (singleton wg))) 'wg)
(print (which wg))"
  "#f
(only-dm vs other not-a-generic)
(#t)
wg
")
 ;; Chapter 6: make and initialize take #key, so a call's arguments after the
 ;; first are keyword/value pairs whatever the applicable methods take --
 ;; here a program's methods that take #rest alone.
 (own-rest-make-takes-pairs
  "(define-method try (f)
  (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <foo> (<object>))
(define-method make ((c (singleton <foo>)) #rest r) r)
(define-class <bar> (<object>))
(define-method initialize ((x <bar>) #rest r) r)
(print (try (method () (make <foo> 7))))
(print (try (method () (make <foo> a: 7))))
(print (try (method () (initialize (make <bar>) 7))))
(print (try (method () (initialize (make <bar>) b: 7))))
(define-generic-function g (x #rest r))
(define-method g ((x <integer>) #rest r) r)
(print (g 1 2))"
  "\"ERR: the arguments after the required ones are not keyword/value pairs\"
(a: 7)
\"ERR: the arguments after the required ones are not keyword/value pairs\"
(b: 7)
(2)
")
 ;; The built-in classes not sealed may be subclassed: <symbol>, <keyword>,
 ;; <character>, <class>, <singleton>, <slot-descriptor>, <method>,
 ;; <generic-function> and <lock>.  An instance is an ordinary one, an
 ;; instance of the built-in class for instance? and dispatch, with none of
 ;; its contents: the library's functions signal errors, and it prints as
 ;; {instance of <c>}.
 (subclass-of-built-in-classes
  "(define-method try (f)
  (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <mysym> (<symbol>))
(define-class <mychar> (<character>))
(define-class <mykw> (<keyword>))
(define-class <mymeth> (<method>))
(define-class <mygf> (<generic-function>))
(define-class <mycls> (<class>))
(define-class <mysing> (<singleton>))
(define-class <mysd> (<slot-descriptor>))
(define-class <mylock> (<lock>))
(define s (make <mysym>))
(define ch (make <mychar>))
(define k (make <mykw>))
(define m (make <mymeth>))
(define g (make <mygf>))
(define c (make <mycls>))
(define sg (make <mysing>))
(define sd (make <mysd>))
(define l (make <mylock>))
(define-method go (name thunk) (print (list name (try thunk))))
(go 'as-string-sym (method () (as <string> s)))
(go 'as-string-kw (method () (as <string> k)))
(go 'as-symbol (method () (as <symbol> s)))
(go 'as-keyword (method () (as <keyword> k)))
(go 'as-integer-char (method () (as <integer> ch)))
(go 'char-upcase (method () (as-uppercase ch)))
(go 'char-downcase (method () (as-lowercase ch)))
(go 'char-less (method () (< ch #\\a)))
(go 'char-less2 (method () (< #\\a ch)))
(go 'char-eq (method () (= ch #\\a)))
(go 'call-method (method () (m 1)))
(go 'call-gf (method () (g 1)))
(go 'apply-gf (method () (apply g '(1))))
(go 'fn-args-m (method () (function-arguments m)))
(go 'fn-args-g (method () (function-arguments g)))
(go 'gf-methods (method () (generic-function-methods g)))
(go 'meth-specs (method () (method-specializers m)))
(go 'applicable (method () (applicable-method? m 1)))
(go 'sorted (method () (sorted-applicable-methods g (list 1))))
(go 'find-method (method () (find-method g (list <object>))))
(go 'make-c (method () (make c)))
(go 'all-supers (method () (all-superclasses c)))
(go 'direct-supers (method () (direct-superclasses c)))
(go 'direct-subs (method () (direct-subclasses c)))
(go 'slot-descs (method () (slot-descriptors c)))
(go 'seal (method () (seal c)))
(go 'mro (method () (make-read-only c)))
(go 'mro-g (method () (make-read-only g)))
(go 'instance-c (method () (instance? 3 c)))
(go 'instance-sg (method () (instance? 3 sg)))
(go 'subclass-c1 (method () (subclass? c <object>)))
(go 'subclass-c2 (method () (subclass? <object> c)))
(go 'slot-getter (method () (slot-getter sd)))
(go 'slot-setter (method () (slot-setter sd)))
(go 'slot-type (method () (slot-type sd)))
(go 'slot-alloc (method () (slot-allocation sd)))
(go 'init-value (method () (init-value sd)))
(go 'init-function (method () (init-function sd)))
(go 'init-keyword (method () (init-keyword sd)))
(go 'slot-value (method () (slot-value 3 sd)))
(go 'print-all (method () (format #f \"~s ~s ~s ~s ~s ~s ~s ~s ~s\" s ch k m g c sg sd l)))
(go 'singleton-of (method () (instance? s (singleton s))))
(go 'id (method () (id? s s)))
(go 'equal (method () (= s s)))
(go 'list-member (method () (member? s (list s))))
(go 'symbol-table (method () (bind ((t (make <table>))) (set! (element t s) 1) (element t s))))
(go 'char-in-string (method () (as <byte-string> (list ch))))
(go 'string-of-char (method () (make <byte-string> size: 1 fill: ch)))
(go 'compose (method () ((compose m) 1)))
(go 'curry (method () ((curry m 1))))
(go 'map (method () (map m '(1))))
(go 'sort-chars (method () (sort (list ch #\\a))))
(define-class <tagged> (<symbol>) (tag init-keyword: tag: init-value: #f))
(define-class <both> (<character> <tagged>))
(define-class <gfx> (<generic-function>) (doc init-keyword: doc:))
(define t1 (make <tagged> tag: 'x))
(define b (make <both> tag: 7))
(print (list (tag t1) (tag b) (instance? b <symbol>) (instance? b <character>) (instance? 'abc <tagged>)))
(print (map (method (c) (all-superclasses c)) (list <tagged> <both> <gfx>)))
(print (list (subclass? <both> <symbol>) (direct-superclasses <both>) (direct-subclasses <symbol>)))
(define-method describe ((x <symbol>)) (list 'symbol))
(define-method describe ((x <character>)) (list 'character))
(define-method describe ((x <tagged>)) (cons 'tagged (next-method)))
(print (list (describe 'a) (describe #\\a) (describe t1) (describe b)))
(define-method print-object ((x <tagged>) stream escape?)
  (format stream \"#<tagged ~s>\" (tag x)))
(print (list t1 b (make <gfx> doc: \"d\")))
(print (doc (make <gfx> doc: \"hello\")))
(define g2 (make <gfx> doc: 1))
(print (try (method () (define-method g2 ((x <integer>)) x))))
(print (try (method () (g2 1))))
(print (list (as <symbol> \"abc\") (id? (as <symbol> \"abc\") 'abc)))
(print (try (method () (singleton t1))))"
  "(as-string-sym \"ERR: not a symbol or keyword: {instance of <mysym>}\")
(as-string-kw \"ERR: not a symbol or keyword: {instance of <mykw>}\")
(as-symbol {instance of <mysym>})
(as-keyword {instance of <mykw>})
(as-integer-char \"ERR: not a character: {instance of <mychar>}\")
(char-upcase \"ERR: not a character: {instance of <mychar>}\")
(char-downcase \"ERR: not a character: {instance of <mychar>}\")
(char-less \"ERR: not a character: {instance of <mychar>}\")
(char-less2 \"ERR: not a character: {instance of <mychar>}\")
(char-eq #f)
(call-method \"ERR: not a function: {instance of <mymeth>}\")
(call-gf \"ERR: not a function: {instance of <mygf>}\")
(apply-gf \"ERR: not a function: {instance of <mygf>}\")
(fn-args-m \"ERR: function-arguments: not a function: {instance of <mymeth>}\")
(fn-args-g \"ERR: function-arguments: not a function: {instance of <mygf>}\")
(gf-methods \"ERR: not a generic function: {instance of <mygf>}\")
(meth-specs \"ERR: not a method: {instance of <mymeth>}\")
(applicable \"ERR: not a function: {instance of <mymeth>}\")
(sorted \"ERR: not a generic function: {instance of <mygf>}\")
(find-method \"ERR: not a generic function: {instance of <mygf>}\")
(make-c \"ERR: not a class: {instance of <mycls>}\")
(all-supers \"ERR: not a class: {instance of <mycls>}\")
(direct-supers \"ERR: not a class: {instance of <mycls>}\")
(direct-subs \"ERR: not a class: {instance of <mycls>}\")
(slot-descs \"ERR: not a class: {instance of <mycls>}\")
(seal \"ERR: not a class: {instance of <mycls>}\")
(mro \"ERR: not a class: {instance of <mycls>}\")
(mro-g \"ERR: not a generic function: {instance of <mygf>}\")
(instance-c \"ERR: not a class or singleton: {instance of <mycls>}\")
(instance-sg \"ERR: not a class or singleton: {instance of <mysing>}\")
(subclass-c1 \"ERR: not a class: {instance of <mycls>}\")
(subclass-c2 \"ERR: not a class: {instance of <mycls>}\")
(slot-getter \"ERR: not a slot descriptor: {instance of <mysd>}\")
(slot-setter \"ERR: not a slot descriptor: {instance of <mysd>}\")
(slot-type \"ERR: not a slot descriptor: {instance of <mysd>}\")
(slot-alloc \"ERR: not a slot descriptor: {instance of <mysd>}\")
(init-value \"ERR: not a slot descriptor: {instance of <mysd>}\")
(init-function \"ERR: not a slot descriptor: {instance of <mysd>}\")
(init-keyword \"ERR: not a slot descriptor: {instance of <mysd>}\")
(slot-value \"ERR: not a slot descriptor: {instance of <mysd>}\")
(print-all \"{instance of <mysym>} {instance of <mychar>} {instance of <mykw>} {instance of <mymeth>} {instance of <mygf>} {instance of <mycls>} {instance of <mysing>} {instance of <mysd>} {instance of <mylock>}\")
(singleton-of #t)
(id #t)
(equal #t)
(list-member ({instance of <mysym>}))
(symbol-table 1)
(char-in-string \"ERR: a <byte-string> holds only 8-bit characters: {instance of <mychar>}\")
(string-of-char \"ERR: make: a <byte-string> holds only 8-bit characters: {instance of <mychar>}\")
(compose \"ERR: not a function: {instance of <mymeth>}\")
(curry \"ERR: not a function: {instance of <mymeth>}\")
(map \"ERR: not a function: {instance of <mymeth>}\")
(sort-chars \"ERR: not a character: {instance of <mychar>}\")
(x 7 #t #t #f)
(({the class <tagged>} {the class <symbol>} {the class <object>}) ({the class <both>} {the class <character>} {the class <tagged>} {the class <symbol>} {the class <object>}) ({the class <gfx>} {the class <generic-function>} {the class <function>} {the class <object>}))
(#t ({the class <character>} {the class <tagged>}) ({the class <mysym>} {the class <tagged>}))
((symbol) (character) (tagged symbol) (character))
(#<tagged x> #<tagged 7> {instance of <gfx>})
\"hello\"
\"ERR: g2 is defined both as a variable and as a generic function\"
\"ERR: not a function: {instance of <gfx>}\"
(abc #t)
{singleton #<tagged x>}
")
 ;; Chapter 6: define-slot on a built-in class gives each of its objects the
 ;; slot -- library instances at once, symbols, characters, numbers and
 ;; functions when first read -- and on a sealed class is an error when run.
 (define-slot-on-built-in-classes
  "(define-method msg (thunk)
  (handler-case (thunk)
    ((<simple-error> condition: c) (condition-format-string c))
    ((<error>) 'other-error)))
(define-class <bag> (<collection>) (items init-value: '()))
(define-class <tagged> (<symbol>))
(define b1 (make <bag>))
(define g1 (make <tagged>))
(define t1 (make <table>))
(define counter 0)
; A library class and the program's: instances made before have it now
(define-slot <collection> serial init-keyword: serial:
  init-function: (method () (set! counter (+ counter 1)) counter))
(print counter)
(print (list (serial b1) (serial t1)))
; An object with no storage of its own takes it when first read
(print (list (serial \"abc\") (serial \"abc\") counter))
(define b2 (make <bag> serial: 100))
(print (list (serial b2) (items b2)))
(print (map slot-getter (slot-descriptors <bag>)))
(print (map slot-getter (slot-descriptors <collection>)))
(print (map slot-getter (slot-descriptors <byte-string>)))
(define-slot <table> label init-value: \"none\")
(define t2 (make <table>))
(set! (label t1) \"one\")
(print (list (label t1) (label t2)))
(define-slot <deque> dq-note init-function: (method () (list 1)))
(define d1 (make <deque>))
(print (id? (dq-note d1) (dq-note d1)))
(define-slot <error> severity init-value: 3)
(print (handler-case (error \"x\") ((<error> condition: c) (severity c))))
(define-slot <symbol> tag init-value: \"sym\")
(print (list (tag 'a) (tag g1)))
(set! (tag g1) \"tagged\")
(set! (tag 'c) \"c\")
(print (list (tag g1) (tag 'b) (tag 'c)))
(define-slot <character> ch-note init-function: (method () (list 2)))
(print (list (id? (ch-note #\\a) (ch-note #\\a)) (id? (ch-note #\\a) (ch-note #\\b))))
(define-slot <generic-function> gf-note)
(print (msg (method () (gf-note print))))
(set! (gf-note print) 'p)
(print (gf-note print))
(define-slot <object> anything init-value: 0)
(print (list (anything 1) (anything 2.5) (anything b1) (anything t1) (anything #t)))
(set! (anything 5) 50)
(print (list (anything 5) (anything 6)))
(define-slot <symbol> anything init-value: 's)
(print (list (anything 'q) (anything 1)))
(define-slot <collection> shared allocation: class init-value: 'shared)
(set! (shared #(1 2)) 'changed)
(print (list (shared b1) (shared \"x\") (shared t1)))
(define-slot <collection> per allocation: each-subclass init-value: 'per)
(set! (per b1) 'bag)
(print (list (per b1) (per b2) (per t1) (per \"s\") (per '(1))))
(define-slot <number> n-each allocation: each-subclass init-value: 'each)
(set! (n-each 1) 'int)
(print (list (n-each 7) (n-each 1/2)))
(define-method descriptor (class getter)
  (bind ((all (slot-descriptors class)))
    (element all (find-key all (method (s) (id? (slot-getter s) getter))))))
(print (slot-value t1 (descriptor <table> serial)))
(print (slot-value 'zz (descriptor <symbol> tag)))
(set! (slot-value 'qq (descriptor <symbol> tag)) \"qq\")
(print (tag 'qq))
(print (msg (method () (slot-value 'zz (descriptor <table> serial)))))
(define-slot <keyword> kw-a)
(define-slot <keyword> kw-b init-value: 1)
(print (list (slot-initialized? foo: kw-a) (slot-initialized? foo: kw-b)))
(set! (kw-a foo:) 3)
(print (list (slot-initialized? foo: kw-a) (slot-initialized? bar: kw-a) (kw-a foo:)))
(define-slot <collection> typed type: <integer> init-value: 1)
(print (msg (method () (set! (typed \"abc\") 'x))))
(print (typed \"abc\"))
; A sealed class is read-only
(print (msg (method () (define-slot <integer> i-note))))
(print (msg (method () (i-note 1))))
(define-class <p> (<object>))
(make-read-only <p>)
(print (msg (method () (define-slot <p> p-note))))
(print (msg (method () (p-note (make <p>)))))"
  "2
(1 2)
(3 4 4)
(100 ())
#({the generic function items} {the generic function serial})
#({the generic function serial})
#()
(\"one\" \"none\")
#t
3
(\"sym\" \"sym\")
(\"tagged\" \"sym\" \"c\")
(#t #f)
\"the slot gf-note is not initialized\"
p
(0 0 0 0 0)
(50 0)
(s 0)
(changed changed changed)
(bag bag per per per)
(int each)
2
\"sym\"
\"qq\"
\"slot-value: the object does not have the slot: ~s\"
(#f #t)
(#t #f 3)
other-error
1
\"define-slot: the class is read-only: ~s\"
\"no applicable method for i-note\"
\"define-slot: the class is read-only: ~s\"
\"no applicable method for p-note\"
")
 ;; Such a slot does not keep its objects alive (Bugs06 C6): those kept
 ;; alive keep their values through the collections that free many more
 ;; that had the slot; a number's value is every number of its value's.
 (define-slot-objects-live-and-die
  "(define-slot <object> tag init-value: 0)
(define keep (make <vector> size: 2000))
(dotimes (i 2000)
  (bind ((p (list i)))
    (set! (tag p) (* i 10))
    (set! (element keep i) p)))
(set! (tag 1.5) 'f)
(set! (tag 'sym) 's)
(set! (tag 7) 'seven)
(set! (tag #\\a) 'a)
(define-method churn (n)
  (dotimes (i n) (set! (tag (vector i)) i) (tag (list i 'x))))
(churn 200000)
(define-method ok? ()
  (bind ((ok #t))
    (dotimes (i 2000)
      (unless (= (tag (element keep i)) (* i 10)) (set! ok #f)))
    ok))
(print (ok?))
(print (list (tag (/ 3.0 2)) (tag 'sym) (tag 7) (tag #\\a) (tag (list 1))))
(set! (tag (element keep 5)) 'five)
(churn 200000)
(print (list (tag (element keep 5)) (tag (element keep 6)) (tag (element keep 1999))))"
  "#t
(f s seven a 0)
(five 60 19990)
")
 ;; A slot's descriptor names the generic functions its variables hold when
 ;; its define-class runs: one make made, or another a define gives it
 ;; (Bugs06 C10); slot-descriptor and slot-initialized? take them.
 (slot-getter-a-made-or-aliased-generic
  "(define g (make <generic-function> required: 1))
(define gs (make <generic-function> required: 2))
(define-class <q> (<object>) (getter: g setter: gs init-value: 1))
(define sd (first (slot-descriptors <q>)))
(define q (make <q>))
(print (list (id? (slot-getter sd) g) (id? (slot-setter sd) gs)))
(print (list (id? (slot-descriptor q g) sd) (slot-initialized? q g)))
(set! (slot-value q sd) 5)
(print (list (g q) (slot-value q sd)))
(define-generic-function label (x))
(define tag label)
(define-class <r> (<object>) (getter: tag init-value: 2))
(define r (make <r>))
(define sr (first (slot-descriptors <r>)))
(print (list (id? (slot-getter sr) label) (id? (slot-descriptor r label) sr)
             (slot-initialized? r tag) (tag r) (label r)))
(define-class <q2> (<q>))
(print (list (id? (slot-descriptor (make <q2>) g) sd) (size (slot-descriptors <q2>))))"
  "(#t #t)
(#t #t)
(5 5)
(#t #t #t 2 2)
(#t 1)
")
 ;; A bad class or slot definition is reported in the same words by both
 ;; implementations.
 (define-class-not-a-variable
  "(define-class 5 (<object>))"
  ""
  :compile-error "define-class: 5 is not a variable name")
 (define-class-superclasses-not-a-list
  "(define-class <a> <object>)"
  ""
  :compile-error "define-class: bad superclass list <object>")
 (define-class-no-superclass
  "(define-class <a> ())"
  ""
  :compile-error "define-class: at least one superclass is needed")
 (define-class-superclass-twice
  "(define-class <a> (<object> <object>))"
  ""
  :compile-error "define-class: <object> is given twice")
 (define-class-inconsistent-precedence
  "(define-class <x> (<object>))
(define-class <y> (<x>))
(define-class <z> (<x> <y>))"
  ""
  :compile-error "inconsistent class precedence for <z>")
 (define-then-define-class
  "(define <zz> 5)
(define-class <zz> (<object>))"
  ""
  :compile-error "<zz> is defined both as a class and otherwise")
 (define-class-then-define
  "(define-class <zz> (<object>))
(define <zz> 5)"
  ""
  :compile-error "<zz> is defined both as a class and otherwise")
 (class-slot-init-function
  "(define-class <a> (<object>) (s allocation: class init-function: (method () 1)))"
  ""
  :compile-error "slot s: a class slot takes only an init-value:")
 (each-subclass-slot-init-keyword
  "(define-class <a> (<object>) (s allocation: each-subclass init-keyword: s:))"
  ""
  :compile-error "slot s: an each-subclass slot takes only an init-value:")
 ;; Chapter 6: a constant slot's value is its init-value, which an init
 ;; argument cannot replace (Bugs05 B5).
 (constant-slot-init-keyword
  "(define-class <x> (<object>) (s allocation: constant init-value: 1 init-keyword: s:))
(print (s (make <x> s: 5)))"
  ""
  :compile-error "slot s: a constant slot takes only an init-value:")
 (constant-slot-init-keyword-define-slot
  "(define-class <x> (<object>))
(define-slot <x> s allocation: constant init-value: 1 init-keyword: s:)"
  ""
  :compile-error "slot s: a constant slot takes only an init-value:")
 (constant-slot-without-value
  "(define-class <a> (<object>) (s allocation: constant))"
  ""
  :compile-error "slot s: a constant slot needs an init-value:")
 (virtual-slot-initialized
  "(define-class <a> (<object>) (s allocation: virtual init-value: 1))"
  ""
  :compile-error "slot s: a virtual slot cannot be initialized")
 (singleton-slot-init-keyword
  "(define v 1)
(define-slot (singleton v) t1 init-keyword: t1:)"
  ""
  :compile-error "slot t1: the slot of a singleton takes no init-keyword")
 (singleton-slot-class-allocation
  "(define-slot (singleton 1) z allocation: class)"
  ""
  :compile-error "slot z: the slot of a singleton must be instance, constant or virtual")
 ;; A slot's getter or setter named after one of the library's functions
 ;; that is not generic, or after a class: the library's own was replaced.
 (slot-named-after-library-function
  "(define-class <x> (<object>) (list init-value: 7))"
  ""
  :compile-error "list is defined both as a variable and as a generic function")
 (slot-setter-named-after-library-function
  "(define-class <x> (<object>) (s init-value: 7 setter: car))"
  ""
  :compile-error "car is defined both as a variable and as a generic function")
 (slot-named-after-class
  "(define-class <q> (<object>) (<q> init-value: 1))"
  ""
  :compile-error "<q> is defined both as a class and otherwise")
 (define-slot-named-after-library-class
  "(define-class <x> (<object>))
(define-slot <x> <integer> init-value: 1)"
  ""
  :compile-error "<integer> is defined both as a class and otherwise")
 ;; A module may not define a variable it imports (chapter 5): not the
 ;; library's classes, nor another module's.
 (define-class-of-library-class
  "(define-class <list> (<object>))"
  ""
  :compile-error "define-class of <list>: the variable is imported from module dylan")
 (define-class-of-library-condition-class
  "(define-class <simple-error> (<error>) (my init-value: 1))"
  ""
  :compile-error "define-class of <simple-error>: the variable is imported from module dylan")
 ;; A shallow copy of an instance made before a define-slot runs gains
 ;; the slot, as the instance does.
 (shallow-copy-gains-later-slot
  "(define-class <a> (<object>) (x init-value: 1))
(define-class <b> (<a>))
(define i (make <a>))
(define j (shallow-copy i))
(define k (shallow-copy (make <b>)))
(define kk (shallow-copy k))
(define-slot <a> w init-value: 'w)
(print (list (w i) (w j) (w k) (w kk) (x j)))"
  "(w w w w 1)
")
 ;; direct-subclasses names the subclasses whose define-class has run
 ;; and finished: not one still to run, never run, or failed.
 (direct-subclasses-defined-so-far
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-generic-function ro1 (x))
(make-read-only ro1)
(define-class <g> (<object>) (y init-value: 1))
(print (direct-subclasses <g>))
(define-method never () (define-class <never> (<g>)))
(print (try (method () (define-class <bad> (<g>) (ok init-value: 1) (ro1 init-value: 2)) 'done)))
(define-class <h> (<g>))
(print (direct-subclasses <g>))
(print (size (direct-subclasses <error>)))
(define-class <z> (<error>))
(print (size (direct-subclasses <error>)))"
  "()
\"ERR: the generic function is read-only: {the generic function ro1}\"
({the class <h>})
3
4
")
 ;; A define-slot whose accessor cannot take its method changes nothing.
 (define-slot-refused-leaves-class
  "(define-method try (f)
  (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-generic-function (setter ro2) (x v))
(make-read-only (setter ro2))
(define-generic-function g3 (x y))
(define-class <e> (<object>) (y init-value: 1))
(print (try (method () (define-slot <e> ro2 init-value: 1) 'done)))
(print (try (method () (define-slot <e> g3 init-value: 1) 'done)))
(print (map slot-getter (slot-descriptors <e>)))
(print (y (make <e>)))"
  "\"ERR: the generic function is read-only: {the generic function (setter ro2)}\"
\"ERR: the parameter list of a method of g3 is not congruent with its generic function\"
#({the generic function y})
1
")
 ;; An instance with no instance slots is one word; the collector moves
 ;; it and writes a forwarding record of two words or more over it.
 (slotless-instances-moved
  "(define-class <e> (<object>))
(define-class <v> (<object>) (k allocation: class init-value: 1))
(define keep '())
(dotimes (i 200000)
  (make <vector> size: 100)
  (set! keep (cons (make <e>) keep))
  (set! keep (cons (shallow-copy (make <v>)) keep))
  (set! keep (cons (list i) keep)))
(print (size keep))
(print (list (object-class (first (cdr keep))) (k (second keep))))"
  "600000
({the class <v>} 1)
")
 ;; A slot descriptor prints with its getter's name, #f for an anonymous
 ;; getter.
 (slot-descriptor-names
  "(define g (make <generic-function> required: 1))
(define-class <q> (<object>) (getter: g init-value: 1))
(print (first (slot-descriptors <q>)))
(define k (make <generic-function> required: 1 debug-name: 'kay))
(define-class <q2> (<object>) (getter: k init-value: 1))
(print (first (slot-descriptors <q2>)))
(define-class <q3> (<object>) (getter: zz init-value: 1))
(print (first (slot-descriptors <q3>)))"
  "{slot #f}
{slot kay}
{slot zz}
")
 ;; A variable may hold any symbol: none is taken to mean it has no value.
 (unassigned-marker-symbol
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define x '<<the-unassigned-value>>)
(print (try (method () x)))
(define y 1)
(set! y (as <symbol> \"<<the-unassigned-value>>\"))
(print (try (method () y)))
(define g (as <symbol> \"<<THE-UNASSIGNED-VALUE>>\"))
(define-method g (a) a)
(print 'after)"
  "<<the-unassigned-value>>
<<the-unassigned-value>>
"
  :error "g is defined both as a variable and as a generic function")
 ;; Of two missing required init-keywords, the first slot's is named
 ;; (Bugs05 C25).
 (required-init-keywords-first-missing
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <c0> (<object>) (s1 required-init-keyword: s1:) (s3 required-init-keyword: s3:))
(print (try (method () (make <c0>))))
(print (try (method () (make <c0> s1: 1))))
(define-class <c1> (<c0>) (s4 required-init-keyword: s4:))
(print (try (method () (make <c1> s3: 3))))
(print (try (method () (make <c1> s1: 1 s3: 3))))"
  "\"ERR: make: the required init-keyword is missing: s1:\"
\"ERR: make: the required init-keyword is missing: s3:\"
\"ERR: make: the required init-keyword is missing: s1:\"
\"ERR: make: the required init-keyword is missing: s4:\"
")
 ;; The respecification is checked when a definition runs, against the
 ;; definitions then in force: a define-slot never run is not one
 ;; (Bugs05 C16), nor one replaced since; a superclass's define-slot with
 ;; a type computed when it runs is checked against a subclass's own slot
 ;; (C17).
 (slot-respecification-when-run
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <a> (<object>) (y init-value: 10))
(define-class <b> (<a>))
(define-slot <b> y init-value: 44)
(define-method never () (define-slot <a> y init-value: 55 allocation: class))
(print (y (make <b>)))
(define-class <p> (<object>) (z init-value: 'z))
(define-class <q> (<p>))
(define-slot <p> z allocation: constant init-value: 9)
(define-slot <q> z init-value: 10 allocation: constant)
(print (list (z (make <p>)) (z (make <q>))))
(define-method pick (c) c)
(define-class <s> (<object>) (x type: <string> init-value: \"s\"))
(define-class <t> (<s>) (x type: <string> init-value: \"t\"))
(print (try (method () (define-slot <s> x type: (pick <integer>) init-value: 3) 'done)))
(print 'after)"
  "44
(9 10)
\"ERR: slot x: the new slot type <string> is not a subtype of the inherited type <integer>\"
after
")
 ;; An instance made while a slot's options are computed has the slots
 ;; before it, whose options are stored as each is computed (Bugs05 C15).
 (instance-made-while-slot-options-computed
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <self3> (<object>) (a init-value: 1)
  (b init-function: (begin (print (try (method () (a (make <self3>))))) (method () 2)))
  (c init-value: (begin (print (try (method () (b (make <self3>))))) 3)))
(print (list (a (make <self3>)) (b (make <self3>)) (c (make <self3>))))"
  "1
2
(1 2 3)
")
 ;; The slots after it are not the class's yet: make does not take their
 ;; init-keywords, nor need their required ones, and their getters and
 ;; setters are not defined.  So no typed slot holds a value of another
 ;; type (Bugs08 C5).
 (slots-after-one-computed-not-yet-the-classes
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define early #f)
(define-class <a> (<object>)
  (y init-value: (begin (set! early (make <a>))
                        (print (try (method () (make <a> d: 1))))
                        (print (try (method () (set! (x early) \"str\"))))
                        (print (try (method () (set! (x early) 7) (x early))))
                        (print (try (method () (x early))))
                        (print (try (method () (make <a> x: 3))))
                        (print (try (method () (make <a> r: 3))))
                        0))
  (d type: <double-float> init-keyword: d:)
  (x type: <integer> init-value: 5)
  (r required-init-keyword: r:))
(define a (make <a> r: 1 d: 2.0))
(print (list (y a) (+ (d a) 1.0) (+ (x a) 1)))
(set! (x a) 8)
(print (x a))
(print (try (method () (make <a> d: 1 r: 1))))
(print (try (method () (make <a>))))"
  "\"ERR: keyword argument not accepted: d:\"
\"ERR: the variable (setter x)@dylan-user has no value\"
\"ERR: the variable (setter x)@dylan-user has no value\"
\"ERR: the variable x@dylan-user has no value\"
\"ERR: keyword argument not accepted: x:\"
\"ERR: keyword argument not accepted: r:\"
(0 3.0 6)
8
\"ERR: 1 is not an instance of {the class <double-float>}\"
\"ERR: make: the required init-keyword is missing: r:\"
")
 ;; A slot option that signals, or exits, cancels the definition
 ;; (chapter 5): the class is not defined, nor below its superclasses,
 ;; and its slots' generic functions have no methods for it -- the slot
 ;; whose option exits, and those after it, have none, as their options
 ;; did not run (Bugs08 B4); run again, it is defined (Bugs07 C6).
 (define-class-cancelled-by-slot-option
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <base> (<object>))
(print (try (method () (define-class <q> (<base>) (r init-value: 1) (cancelled-slot init-value: (error \"boom\")) (u init-value: 3)))))
(print (try (method () <q>)))
(print (list (direct-subclasses <base>) (size (generic-function-methods r)) (try (method () cancelled-slot))))
(print (try (method () (define-class <t> (<base>) (a init-value: 1) (b type: (error \"type boom\"))))))
(print (try (method () (make <t>))))
(print (bind-exit (k) (define-class <q2> (<base>) (c init-value: 1) (d init-value: (k 'left)))))
(print (try (method () <q2>)))
(print (list (direct-subclasses <base>) (size (generic-function-methods c))))
(define-method def (v) (define-class <w> (<base>) (p init-value: (v)) (q init-value: 2)))
(print (try (method () (def (method () (error \"first\"))))))
(print (try (method () <w>)))
(print (def (method () 10)))
(print (list (p (make <w>)) (q (make <w>)) (direct-subclasses <base>)))"
  "\"ERR: boom\"
\"ERR: the variable <q>@dylan-user has no value\"
(() 0 \"ERR: the variable cancelled-slot@dylan-user has no value\")
\"ERR: type boom\"
\"ERR: the variable <t>@dylan-user has no value\"
left
\"ERR: the variable <q2>@dylan-user has no value\"
(() 0)
\"ERR: first\"
\"ERR: the variable <w>@dylan-user has no value\"
<w>
(10 2 ({the class <w>}))
")
 ;; Chapter 6: an anonymous method's specializers are evaluated when the
 ;; method is made, each to a class or a singleton -- the error is then,
 ;; whether or not the method is used or called (Bugs05 B1).
 (method-specializer-checked-when-made
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (method ((x 5)) x))))
(print (try (method () ((method ((x 5)) x) 5))))
(define-method mk (s) (method ((x s)) x))
(print (try (method () (mk 7))))
(print (try (method () (mk \"a\"))))
(print (try (method () ((mk <integer>) 3))))
(print (try (method () ((mk (singleton 3)) 3))))
(print (try (method () (bind ((y 2)) (method ((x y)) (+ x y))))))
(print (try (method () (bind ((m (method ((x 9)) x))) 1))))
(print (try (method () (bind-methods ((m ((x 9)) x)) 1))))
(print (try (method () (bind-methods ((m ((x 9)) x)) (m 1)))))"
  "\"ERR: not a class or singleton: 5\"
\"ERR: not a class or singleton: 5\"
\"ERR: not a class or singleton: 7\"
\"ERR: not a class or singleton: \\\"a\\\"\"
3
3
\"ERR: not a class or singleton: 2\"
\"ERR: not a class or singleton: 9\"
\"ERR: not a class or singleton: 9\"
\"ERR: not a class or singleton: 9\"
")
 ;; Chapter 6: a program's methods on the library's add-slot, add-method,
 ;; remove-method, remove-slot, freeze-methods and (setter
 ;; direct-superclasses) must be congruent with them, slot getters
 ;; included (Bugs05 B14).
 (library-generic-getter-not-congruent
  "(define-class <a> (<object>) (add-slot init-value: 1)) (print (add-slot (make <a>)))"
  ""
  :error "the parameter list of a method of add-slot is not congruent with its generic function")
 (library-generic-method-not-congruent
  "(print 1) (define-method add-method (x) x) (print 2)"
  "1
"
  :error "the parameter list of a method of add-method is not congruent with its generic function")
 (library-generic-bare-key-not-congruent
  "(print 1) (define-method remove-method (x #key) x) (print 2)"
  "1
"
  :error "the parameter list of a method of remove-method is not congruent with its generic function")
 (library-generic-keys-not-accepted
  "(define-method add-slot ((o <integer>) #key getter) getter) (print (add-slot 1 getter: 2))"
  ""
  :error "a method of add-slot does not accept the keys its generic function names: setter: type: init-value: init-function: init-keyword: required-init-keyword: debug-name: allocation:")
 (library-generic-congruent-methods
  "(define-method add-method ((g <integer>) m) 7)
(print (add-method 1 2))
(define-method freeze-methods ((x <integer>) #rest r) (list x r))
(print (freeze-methods 4))
(define-method add-slot ((o <integer>) #rest r) r)
(print (add-slot 1 getter: 2))
(define-method remove-slot ((o <integer>) s) s)
(print (remove-slot 1 2))
(define-method (setter direct-superclasses) ((x <integer>) (y <integer>)) 5)
(print (set! (direct-superclasses 2) 3))"
  "7
(4 ())
(getter: 2)
2
3
")
 ;; Chapter 6: a method accepts only the keys it names, so a bare #key
 ;; accepts none of those its generic function names (Bugs05 B14).
 (generic-keys-not-accepted-bare-key
  "(define-generic-function g (x #key a))
(define-method g (x #key) x)
(print (g 3))"
  ""
  :error "a method of g does not accept the keys its generic function names: a:")
 ;; Defining forms given what is not a class, or a name defined
 ;; otherwise, are worded alike, each object as write writes it; a class
 ;; whose superclasses lead back to it reads a variable with no value
 ;; (Bugs05 B17).
 (define-slot-owner-not-a-class
  "(define-slot \"x\" b init-value: 2)"
  ""
  :error "define-slot: the owner must be a singleton or a class: \"x\"")
 (specializer-literal-not-a-class
  "(define-method g ((a \"s\")) 1)"
  ""
  :compile-error "not a class or singleton: \"s\"")
 (specializer-library-function
  "(define-method g ((a car)) 1)"
  ""
  :compile-error "not a class or singleton: {method car}")
 (superclass-library-generic
  "(define-class <a> (size))"
  ""
  :compile-error "not a class: {the generic function size}")
 (superclass-cycle
  "(print 0) (define-class <a> (<b>)) (define-class <b> (<a>) (s init-value: 1)) (define-method f ((x <a>)) (s x)) (print (f (make <b>)))"
  "0
"
  :error "the variable <b>@dylan-user has no value")
 (superclass-self
  "(define-class <x> (<x>))"
  ""
  :error "the variable <x>@dylan-user has no value")
 (define-method-library-function
  "(define-method list ((a <integer>)) 1)"
  ""
  :compile-error "list is defined both as a variable and as a generic function")
 (define-generic-library-class
  "(define-generic-function <list> (x))"
  ""
  :error "<list> is defined both as a class and otherwise")
 (getter-library-class
  "(define-class <a> (<object>) (s getter: <list>))"
  ""
  :compile-error "<list> is defined both as a class and otherwise")
 ;; Chapter 6: define-slot gives the live instances the slot and its
 ;; accessors their methods before their initial values are computed
 ;; (Bugs05 B17).
 (define-slot-live-instances
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"~a\" c))))
(define-class <a> (<object>))
(define a (make <a>))
(define b (make <a>))
(define-slot <a> s2 init-function: (method () 7))
(print (list (s2 a) (s2 b)))
(define n 0)
(define-slot <a> s4 init-function: (method () (set! n (+ n 1)) n))
(print (sort (list (s4 a) (s4 b))))
(define-slot <a> s5 init-function: (method () (slot-initialized? a s5)))
(print (s5 a))
(print (try (method () (define-slot <a> sl init-function: (method () (sl a))))))"
  "(7 7)
(1 2)
#f
\"the slot sl is not initialized\"
")
 ;; A chain of 30 diamonds: 90 classes, but 2^30 paths from the last to
 ;; <object>.  Each class is visited once, so it is defined, tested and
 ;; given a slot at once (Bugs07 B4).
 (diamond-chain
  "(define-class <d0> (<object>))
(define-class <a1> (<d0>)) (define-class <b1> (<d0>)) (define-class <d1> (<a1> <b1>))
(define-class <a2> (<d1>)) (define-class <b2> (<d1>)) (define-class <d2> (<a2> <b2>))
(define-class <a3> (<d2>)) (define-class <b3> (<d2>)) (define-class <d3> (<a3> <b3>))
(define-class <a4> (<d3>)) (define-class <b4> (<d3>)) (define-class <d4> (<a4> <b4>))
(define-class <a5> (<d4>)) (define-class <b5> (<d4>)) (define-class <d5> (<a5> <b5>))
(define-class <a6> (<d5>)) (define-class <b6> (<d5>)) (define-class <d6> (<a6> <b6>))
(define-class <a7> (<d6>)) (define-class <b7> (<d6>)) (define-class <d7> (<a7> <b7>))
(define-class <a8> (<d7>)) (define-class <b8> (<d7>)) (define-class <d8> (<a8> <b8>))
(define-class <a9> (<d8>)) (define-class <b9> (<d8>)) (define-class <d9> (<a9> <b9>))
(define-class <a10> (<d9>)) (define-class <b10> (<d9>)) (define-class <d10> (<a10> <b10>))
(define-class <a11> (<d10>)) (define-class <b11> (<d10>)) (define-class <d11> (<a11> <b11>))
(define-class <a12> (<d11>)) (define-class <b12> (<d11>)) (define-class <d12> (<a12> <b12>))
(define-class <a13> (<d12>)) (define-class <b13> (<d12>)) (define-class <d13> (<a13> <b13>))
(define-class <a14> (<d13>)) (define-class <b14> (<d13>)) (define-class <d14> (<a14> <b14>))
(define-class <a15> (<d14>)) (define-class <b15> (<d14>)) (define-class <d15> (<a15> <b15>))
(define-class <a16> (<d15>)) (define-class <b16> (<d15>)) (define-class <d16> (<a16> <b16>))
(define-class <a17> (<d16>)) (define-class <b17> (<d16>)) (define-class <d17> (<a17> <b17>))
(define-class <a18> (<d17>)) (define-class <b18> (<d17>)) (define-class <d18> (<a18> <b18>))
(define-class <a19> (<d18>)) (define-class <b19> (<d18>)) (define-class <d19> (<a19> <b19>))
(define-class <a20> (<d19>)) (define-class <b20> (<d19>)) (define-class <d20> (<a20> <b20>))
(define-class <a21> (<d20>)) (define-class <b21> (<d20>)) (define-class <d21> (<a21> <b21>))
(define-class <a22> (<d21>)) (define-class <b22> (<d21>)) (define-class <d22> (<a22> <b22>))
(define-class <a23> (<d22>)) (define-class <b23> (<d22>)) (define-class <d23> (<a23> <b23>))
(define-class <a24> (<d23>)) (define-class <b24> (<d23>)) (define-class <d24> (<a24> <b24>))
(define-class <a25> (<d24>)) (define-class <b25> (<d24>)) (define-class <d25> (<a25> <b25>))
(define-class <a26> (<d25>)) (define-class <b26> (<d25>)) (define-class <d26> (<a26> <b26>))
(define-class <a27> (<d26>)) (define-class <b27> (<d26>)) (define-class <d27> (<a27> <b27>))
(define-class <a28> (<d27>)) (define-class <b28> (<d27>)) (define-class <d28> (<a28> <b28>))
(define-class <a29> (<d28>)) (define-class <b29> (<d28>)) (define-class <d29> (<a29> <b29>))
(define-class <a30> (<d29>)) (define-class <b30> (<d29>)) (define-class <d30> (<a30> <b30>))
(define x (make <d30>))
(print (instance? x <string>))
(print (instance? x <d0>))
(print (subclass? <d30> <a1>))
(define-slot <d0> tag init-value: 'zero)
(print (tag x))
(define-class <z> (<d30>))
(print (instance? (make <z>) <b3>))
(print (tag (make <z>)))
(print (size (slot-descriptors <z>)))"
  "#f
#t
#t
zero
#t
zero
1
")
 ;; find-method of a dotted list is a <type-error> of its tail (design
 ;; note 16); a circular list is the specializers of no method (Bugs08 B13)
 (find-method-of-a-dotted-list
  "(define-method try (f) (handler-case (f) ((<type-error> condition: c) (format #f \"TYPE-ERR: ~a\" c)) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-generic-function dd (x))
(define-method dd ((x <integer>)) x)
(print (try (method () (find-method dd (cons <integer> 2)))))
(print (try (method () (find-method dd (list* <integer> <string> 2)))))
(print (try (method () (find-method dd 5))))
(print (try (method () (find-method dd (list <integer>)))))
(print (try (method () (find-method dd (list <string>)))))
(print (try (method () (find-method dd (list <integer> <integer>)))))
(print (try (method () (size (cons 1 2)))))
(define c (bind ((x (list <integer> <integer>))) (set! (cdr (cdr x)) x) x))
(print (try (method () (find-method dd c))))
(define c1 (bind ((x (list <integer>))) (set! (cdr x) x) x))
(print (try (method () (find-method dd c1))))
(print (try (method () (find-method dd '()))))"
  "\"TYPE-ERR: 2 is not an instance of {the class <list>}\"
\"TYPE-ERR: 2 is not an instance of {the class <list>}\"
\"ERR: not a list: 5\"
{a method on dd}
#f
#f
\"TYPE-ERR: 2 is not an instance of {the class <list>}\"
#f
#f
#f
")
 ;; make <generic-function> takes a list of keys as key?:, or any other true
 ;; value as #key alone (Bugs08 B12)
 (generic-function-key-p-not-a-list
  "(define g1 (make <generic-function> required: 1 key?: #t))
(print (bind ((#rest r (function-arguments g1))) r))
(define g2 (make <generic-function> required: 1 key?: (vector a: b:)))
(print (bind ((#rest r (function-arguments g2))) r))
(define g3 (make <generic-function> required: 1 key?: '(a: b:)))
(print (bind ((#rest r (function-arguments g3))) r))
(define g4 (make <generic-function> required: 1 key?: '()))
(print (bind ((#rest r (function-arguments g4))) r))
(define g5 (make <generic-function> required: 1 key?: \"ab\"))
(print (bind ((#rest r (function-arguments g5))) r))
(define g6 (make <generic-function> required: 1 key?: 5 rest?: #t))
(print (bind ((#rest r (function-arguments g6))) r))
(define g7 (make <generic-function> required: 2))
(print (bind ((#rest r (function-arguments g7))) r))"
  "(1 #f ())
(1 #f ())
(1 #f (a: b:))
(1 #f ())
(1 #f ())
(1 #t ())
(2 #f #f)
")
 ;; A class hierarchy 20 deep, whose make walks a table of the classes'
 ;; flags, and precedence lists with multiple inheritance (Bugs08 B10)
 (deep-class-chain
  "(define-class <k0> (<object>) (s0 init-value: 0))
(define-class <k1> (<k0>))
(define-class <k2> (<k1>))
(define-class <k3> (<k2>))
(define-class <k4> (<k3>))
(define-class <k5> (<k4>))
(define-class <k6> (<k5>))
(define-class <k7> (<k6>))
(define-class <k8> (<k7>))
(define-class <k9> (<k8>))
(define-class <k10> (<k9>))
(define-class <k11> (<k10>))
(define-class <k12> (<k11>))
(define-class <k13> (<k12>))
(define-class <k14> (<k13>))
(define-class <k15> (<k14>))
(define-class <k16> (<k15>))
(define-class <k17> (<k16>))
(define-class <k18> (<k17>))
(define-class <k19> (<k18>))
(define-class <k20> (<k19>))
(define k (make <k20>))
(print (list (size (all-superclasses <k20>)) (s0 k) (instance? k <k3>) (first (all-superclasses <k20>)) (element (all-superclasses <k20>) 20)))
(define-class <a> (<object>))
(define-class <b> (<object>))
(define-class <c> (<a> <b>))
(define-class <d> (<b> <a>))
(define-class <e> (<a>))
(define-class <f> (<e> <b>))
(define-class <g> (<c> <f>))
(define-class <h> (<e> <c>))
(print (all-superclasses <g>))
(print (all-superclasses <h>))"
  "(22 0 #t {the class <k20>} {the class <k0>})
({the class <g>} {the class <c>} {the class <f>} {the class <e>} {the class <a>} {the class <b>} {the class <object>})
({the class <h>} {the class <e>} {the class <c>} {the class <a>} {the class <b>} {the class <object>})
")
 ;; A define-slot refused for a subclass's own slot changes nothing; one
 ;; whose init function signals keeps the slot (Bugs08 L1)
 (refused-define-slot-changes-nothing
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <a2> (<object>))
(define-class <b2> (<a2>) (y2 init-value: 2))
(define-class <c2> (<b2>) (cz2 init-value: 3))
(define c2 (make <c2>))
(print (try (method () (define-slot <a2> y2 type: <integer> init-value: 7) 'added)))
(print (try (method () (list (y2 c2) (cz2 c2)))))
(print (try (method () (list (y2 (make <c2>)) (cz2 (make <c2>))))))
(print (try (method () (y2 (make <a2>)))))
(define-class <e> (<object>) (e1 init-value: 1))
(define e (make <e>))
(define n 0)
(print (try (method () (define-slot <e> e2 init-function: (method () (set! n (+ n 1)) (error \"init\"))) 'added)))
(print (try (method () (e2 e))))
(print (try (method () (e2 (make <e>)))))
(print (try (method () (list n (size (slot-descriptors <e>))))))"
  "\"ERR: slot y2: redefining an inherited slot must respecify its type:\"
(2 3)
(2 3)
\"ERR: no applicable method for y2\"
\"ERR: init\"
\"ERR: the slot e2 is not initialized\"
\"ERR: init\"
(2 2)
")
 ;; A define-slot on a library class refused for a program subclass's own
 ;; slot changes nothing (Bugs08 L1)
 (refused-define-slot-on-a-library-class
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <my> (<deque>) (mq init-value: 1))
(define-class <my2> (<my>))
(print (try (method () (define-slot <deque> mq type: <integer> init-value: 7) 'added)))
(print (try (method () (mq (make <deque>)))))
(print (try (method () (list (mq (make <my>)) (mq (make <my2>))))))
(define-class <ok> (<deque>) (mr init-value: 1 type: <integer>))
(print (try (method () (define-slot <deque> mr type: <integer> init-value: 7) 'added)))
(print (try (method () (list (mr (make <deque>)) (mr (make <ok>))))))"
  "\"ERR: slot mq: redefining an inherited slot must respecify its type:\"
\"ERR: no applicable method for mq\"
(1 1)
added
(7 1)
")
 ;; An instance made while a slot option is computed: the later slots are
 ;; not the class's yet, and the instance gets them when they are (Bugs08 B3)
 (early-instance-gets-later-slots
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define early #f)
(define-class <a> (<object>)
  (y init-value: (begin (set! early (make <a>))
                        (p \"x\" (method () (x early)))
                        (p \"set x\" (method () (set! (x early) 7)))
                        (p \"make x:\" (method () (make <a> x: 3)))
                        (p \"descriptors\" (method () (size (slot-descriptors <a>))))
                        0))
  (x init-value: 5 init-keyword: x:))
(p \"after x\" (method () (x early)))
(p \"after descriptors\" (method () (size (slot-descriptors <a>))))
(define early2 #f)
(define-class <a2> (<object>)
  (y2 init-value: (begin (set! early2 (make <a2>)) 0))
  (x2 init-value: 5))
(p \"x2\" (method () (x2 early2)))
(p \"y2\" (method () (y2 early2)))"
  "x: \"ERR: the variable x@dylan-user has no value\"
set x: \"ERR: the variable (setter x)@dylan-user has no value\"
make x:: \"ERR: keyword argument not accepted: x:\"
descriptors: 0
after x: 5
after descriptors: 2
x2: 5
y2: 0
")
 ;; A slot option sees the getters of the slots before it, not its own or
 ;; those after it, however the option is written (Bugs08 B4)
 (slot-options-see-earlier-getters
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-class <c> (<object>) (s init-value: 1) (t init-value: s))
(p \"1\" (method () (t (make <c>))))

(p \"3\" (method () (define-class <e> (<object>) (t3 init-value: s3) (s3 init-value: (list 1))) (t3 (make <e>))))
(p \"3 again\" (method () (list s3 t3)))
(define-method m (k)
  (define-class <f> (<object>) (x init-value: 1) (y init-value: (if k (error \"no\") 2)))
  <f>)
(p \"first\" (method () (m #t)))
(p \"y\" (method () (list y)))
(p \"x\" (method () (list x)))
(define-class <h> (<object>)
  (a init-value: (begin (p \"a var\" (method () a)) (p \"b var\" (method () b)) 1))
  (b init-value: (begin (p \"a var 2\" (method () a)) (p \"b var 2\" (method () b)) 2)))
(p \"b\" (method () (b (make <h>))))"
  "1: {the generic function s}
3: \"ERR: the variable s3@dylan-user has no value\"
3 again: \"ERR: the variable s3@dylan-user has no value\"
first: \"ERR: no\"
y: \"ERR: the variable y@dylan-user has no value\"
x: ({the generic function x})
a var: \"ERR: the variable a@dylan-user has no value\"
b var: \"ERR: the variable b@dylan-user has no value\"
a var 2: {the generic function a}
b var 2: \"ERR: the variable b@dylan-user has no value\"
b: 2
")
 ;; Instances made while slot options are computed: init functions, types,
 ;; required keywords, subclasses, define-slot, and a definition that exits
 ;; and runs again (Bugs08 B3)
 (instances-made-while-options-are-computed
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define early '())
(define n 0)
(define-class <a> (<object>)
  (y init-value: (begin (set! early (cons (make <a>) early)) 0))
  (z init-function: (method () (set! n (+ n 1)) (list 'z n)))
  (w type: <integer> init-value: (begin (set! early (cons (make <a>) early)) 9))
  (v required-init-keyword: v:))
(p \"early\" (method () (map (method (e) (list (y e) (z e) (w e))) early)))
(p \"v\" (method () (map (method (e) (v e)) early)))
(p \"later\" (method () (bind ((a (make <a> v: 1))) (list (y a) (z a) (w a) (v a)))))
(define-class <b> (<a>) (u init-value: 3))
(p \"sub\" (method () (bind ((b (make <b> v: 2))) (list (y b) (z b) (w b) (v b) (u b)))))
(define-slot <a> extra init-value: (begin (set! early (cons (make <a> v: 0) early)) 'e))
(p \"extra\" (method () (map extra early)))
(define-method def (k)
  (define-class <c> (<object>)
    (q init-value: (begin (set! early (make <c>)) (if k (error \"stop\") 1)))
    (r init-value: 2))
  (list (q early) (r early)))
(p \"def #f\" (method () (def #f)))
(p \"def #t\" (method () (def #t)))
(p \"q after\" (method () (list q)))
(p \"def #f again\" (method () (def #f)))"
  "early: ((0 (z 2) 9) (0 (z 1) 9))
v: \"ERR: the slot v is not initialized\"
later: (0 (z 3) 9 1)
sub: (0 (z 4) 9 2 3)
extra: (e e e)
def #f: (1 2)
def #t: \"ERR: stop\"
q after: ({the generic function q})
def #f again: (1 2)
")
 ;; A redefined slot that gives allocation: instance respecifies its
 ;; allocation; one that gives none, of a slot that was not instance, does
 ;; not (Bugs10 B13).
 (redefined-slot-given-allocation-instance
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-class <s1> (<object>) (cnt allocation: class init-value: 0))
(define-class <s2> (<s1>) (cnt allocation: instance init-value: 5))
(p 1 (method () (cnt (make <s2>))))
(p 2 (method () (cnt (make <s1>))))
(define-class <k1> (<object>) (kk allocation: constant init-value: 7))
(define-class <k2> (<k1>) (kk allocation: instance init-value: 8))
(p 3 (method () (list (kk (make <k1>)) (kk (make <k2>)))))
(p 4 (method () (define-class <s3> (<s1>) (cnt init-value: 6)) 'defined))
(define-class <e1> (<object>) (ee allocation: each-subclass init-value: 1))
(p 5 (method () (define-class <e2> (<e1>) (ee allocation: instance init-value: 2)) (ee (make <e2>))))
(p 6 (method () (define-class <e3> (<e1>) (ee init-value: 2)) 'defined))
(define-class <i1> (<object>) (ii init-value: 1))
(p 7 (method () (define-class <i2> (<i1>) (ii allocation: instance init-value: 2)) (ii (make <i2>))))
(define-class <m1> (<object>))
(define-class <m2> (<m1>))
(define-slot <m1> mm allocation: class init-value: 3)
(p 8 (method () (define-slot <m2> mm allocation: instance init-value: 4) (list (mm (make <m1>)) (mm (make <m2>)))))
(p 9 (method () (map slot-allocation (slot-descriptors <s2>))))"
  "1: 5
2: 0
3: (7 8)
4: \"ERR: slot cnt: redefining an inherited slot must respecify its allocation:\"
5: 2
6: \"ERR: slot ee: redefining an inherited slot must respecify its allocation:\"
7: 2
8: (3 4)
9: #(instance)
")

 ;; A define-class whose slot's type, class init-value or respecification
 ;; is refused defines the getters of that slot and the slots before it,
 ;; with no methods of the refused slot's, in both (Bugs10 C8).
 (refused-slot-defines-getters-up-to-it
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method id (x) x)
(p 0 (method () (define-class <c2> (<object>) (s2 type: <integer> init-value: \"x\" allocation: class)) 'ok))
(p 1 (method () s2))
(p 2 (method () <c2>))
(p 3 (method () (define-class <c3> (<object>) (a3 init-value: 1) (s3 type: <integer> init-value: \"x\" allocation: each-subclass) (b3 init-value: 2)) 'ok))
(p 4 (method () (list a3 s3 b3)))
(p 5 (method () (define-class <c4> (<object>) (a4 init-value: 1) (s4 type: <integer> init-value: (id \"x\") allocation: each-subclass) (b4 init-value: 2)) 'ok))
(p 6 (method () (list a4 s4 b4)))
(p 7 (method () (define-class <c5> (<object>) (a5 init-value: 1) (s5 type: (id 3)) (b5 init-value: 2)) 'ok))
(p 8 (method () (list a5 s5 b5)))
(p 9 (method () (define-class <c6> (<object>) (a6 init-value: 1) (s6 type: <integer> init-value: \"x\" allocation: constant) (b6 init-value: 2)) 'ok))
(p 10 (method () (list a6 s6 b6)))
(p 11 (method () (list <c3> <c4> <c5> <c6>)))
(define-class <pp> (<object>) (q type: <integer> init-value: 1))
(p 1 (method () (define-class <c7> (<pp>) (a7 init-value: 1) (q type: <string> init-value: \"s\") (b7 init-value: 2)) 'ok))
(p 2 (method () (list a7 b7)))
(p 3 (method () (define-class <c8> (<pp>) (a8 init-value: (id 1)) (q type: <string> init-value: \"s\") (b8 init-value: 2)) 'ok))
(p 4 (method () (list a8 b8)))"
  "0: \"ERR: \\\"x\\\" is not an instance of {the class <integer>}\"
1: {the generic function s2}
2: \"ERR: the variable <c2>@dylan-user has no value\"
3: \"ERR: \\\"x\\\" is not an instance of {the class <integer>}\"
4: \"ERR: the variable b3@dylan-user has no value\"
5: \"ERR: \\\"x\\\" is not an instance of {the class <integer>}\"
6: \"ERR: the variable b4@dylan-user has no value\"
7: \"ERR: the type of the slot s5 is not a class or singleton: 3\"
8: \"ERR: the variable b5@dylan-user has no value\"
9: \"ERR: \\\"x\\\" is not an instance of {the class <integer>}\"
10: \"ERR: the variable b6@dylan-user has no value\"
11: \"ERR: the variable <c3>@dylan-user has no value\"
1: \"ERR: slot q: the new slot type <string> is not a subtype of the inherited type <integer>\"
2: \"ERR: the variable b7@dylan-user has no value\"
3: \"ERR: slot q: the new slot type <string> is not a subtype of the inherited type <integer>\"
4: \"ERR: the variable b8@dylan-user has no value\"
")
 ;; A slot inherited along two paths is compared when the define-class runs,
 ;; against the definitions then in force, not when compiling: a define-slot
 ;; before it counts, and one never run does not (Bugs10 C7).
 (inherited-slots-compared-when-defined
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-class <a2> (<object>) (y init-value: 1))
(define-class <b2> (<object>) (y init-value: 2))
(define-slot <b2> y init-value: 1)
(define-class <c2> (<a2> <b2>))
(p 1 (method () (y (make <c2>))))
(define-class <a3> (<object>) (z init-value: 2))
(define-class <b3> (<object>) (z init-value: 1))
(define-method mk () (define-class <c3> (<a3> <b3>)) 'made)
(p 2 (method () (mk)))
(define-slot <b3> z init-value: 2)
(p 3 (method () (mk)))
(p 4 (method () (z (make <c3>))))
(define-method never () (define-class <c4> (<a3> <a2>)))
(define-class <a5> (<object>) (w init-value: 1 type: <object>))
(define-class <b5> (<object>) (w init-value: 1))
(define-class <c5> (<a5> <b5>))
(p 5 (method () (w (make <c5>))))
(define-class <a6> (<object>) (v init-value: 1 setter: #f))
(define-class <b6> (<object>) (v init-value: 1))
(p 6 (method () (define-class <c6> (<a6> <b6>)) 'made))
(define-class <a7> (<object>) (u allocation: class init-value: 3))
(define-class <b7> (<object>) (u init-value: 3))
(p 7 (method () (define-class <c7> (<a7> <b7>)) 'made))
(define-class <d8> (<a2>))
(define-class <e8> (<a2>) (y init-value: 9))
(p 8 (method () (define-class <f8> (<d8> <e8>)) (y (make <f8>))))
(p 9 (method () (define-class <g8> (<e8> <d8>)) (y (make <g8>))))"
  "1: 1
2: \"ERR: <c3> inherits two different definitions of the slot z, from <a3> and <b3>\"
3: made
4: 2
5: 1
6: \"ERR: <c6> inherits two different definitions of the slot v, from <a6> and <b6>\"
7: \"ERR: <c7> inherits two different definitions of the slot u, from <a7> and <b7>\"
8: 9
9: 9
")
 ;; A program's method on a slot's getter or setter applies to the
 ;; instances of the classes below its class too, which have no accessor
 ;; methods of their own for a slot they inherit (chapters 6 and 10;
 ;; Bugs11 L1)
 (accessor-method-on-a-class-between
  "(define-class <view> (<object>) (pos init-value: 10))
(define-class <dview> (<view>))
(define-class <sub-early> (<dview>))
(define-method pos ((v <dview>)) (list 'filtered (next-method)))
(define-class <sub-late> (<dview>))
(print (list (pos (make <view>)) (pos (make <dview>)) (pos (make <sub-early>)) (pos (make <sub-late>))))
(define-method pos ((v <view>)) 'replaced)
(print (list (pos (make <view>)) (pos (make <sub-early>)) (size (generic-function-methods pos))))
(define-class <acct> (<object>) (balance init-value: 0) (rate allocation: each-subclass init-value: 1))
(define-class <checked> (<acct>))
(define-method (setter balance) ((a <checked>) v)
  (if (< v 0) (error \"overdrawn\") (next-method)))
(define-method rate ((a <checked>)) (* 10 (next-method)))
(define-class <gold> (<checked>))
(define-method try (a)
  (handler-case (begin (set! (balance a) -5) (list 'stored (balance a) 'rate (rate a)))
    ((<error> condition: c) (list 'refused 'rate (rate a)))))
(print (try (make <checked>)))
(print (try (make <gold>)))
(define g (make <gold>))
(set! (balance g) 7)
(set! (rate g) 3)
(print (list (balance g) (rate g) (rate (make <checked>)) (rate (make <acct>))))
(define-class <left> (<object>) (l init-value: 'l))
(define-class <right> (<object>) (r init-value: 'r) (r2 init-value: 'r2))
(define-class <both> (<left> <right>) (b init-value: 'b))
(define-class <more> (<right> <left>))
(define-method r2 ((x <both>)) (list 'both (next-method)))
(define-class <below> (<both>) (z init-value: 'z))
(print (list (l (make <both>)) (r (make <both>)) (r2 (make <below>)) (l (make <more>)) (r2 (make <more>)) (z (make <below>))))"
  "(10 (filtered 10) (filtered 10) (filtered 10))
(replaced (filtered replaced) 2)
(refused rate 10)
(refused rate 10)
(7 30 10 1)
(l r (both r2) l r2 z)
")
 ;; The specializer of a library method written without one is the class
 ;; the manual gives its first argument (Bugs11 C7)
 (library-method-specializers
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(p 1 (method () (map method-specializers (list - / max min curry rcurry compose complement conjoin disjoin caar cadr cddr car cdr apply))))
(p 2 (method () (list (applicable-method? - \"a\") (applicable-method? max #\\z) (applicable-method? curry 1) (applicable-method? cadr 5) (applicable-method? - 1) (applicable-method? max 1 2 3) (applicable-method? cadr '(1 2)))))"
  "1: (({the class <number>}) ({the class <number>}) ({the class <real>}) ({the class <real>}) ({the class <function>}) ({the class <function>}) ({the class <function>}) ({the class <function>}) ({the class <function>}) ({the class <function>}) ({the class <list>}) ({the class <list>}) ({the class <list>}) ({the class <list>}) ({the class <list>}) ({the class <function>}))
2: (#f #f #f #f #t #t #t)
")
 ;; Too many sample arguments make a method inapplicable, as too few do,
 ;; unless it has #rest or #key (chapter 10; Bugs11 B4)
 (too-many-sample-arguments
  "(define-method p (n f) (format #t \"~a: ~s~%\" n (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c)))))
(define-method one ((x <integer>)) x)
(define-method opt ((x <integer>) #key k) x)
(define-method more ((x <integer>) #rest r) x)
(define-method plain (x y) x)
(p 3 (method () (list (applicable-method? abs 1 2) (applicable-method? one 1 2) (applicable-method? one) (applicable-method? one 1)
                      (applicable-method? opt 1 k: 2) (applicable-method? more 1 2 3) (applicable-method? plain 1) (applicable-method? plain 1 2) (applicable-method? plain 1 2 3)
                      (applicable-method? (method (x) x) 1 2) (applicable-method? (method (x #rest y) x) 1 2)
                      (applicable-method? car '(1) 2) (applicable-method? caar '((1)) 2) (applicable-method? list 1 2 3) (applicable-method? id? 1 2 3))))
(p 4 (method () (list (size (sorted-applicable-methods one 1 2)) (size (sorted-applicable-methods one 1)) (size (sorted-applicable-methods one))
                      (size (sorted-applicable-methods opt 1 k: 2)) (size (sorted-applicable-methods more 1 2 3)) (size (sorted-applicable-methods size '(1) 2)))))
(p 5 (method () (list (one 1) (opt 1 k: 3) (more 1 2 3) (plain 1 2))))"
  "3: (#f #f #f #t #t #t #f #t #f #f #t #f #f #t #t)
4: (0 1 0 1 1 0)
5: (1 1 1 1)
")
 ;; A define-class refused for a later slot leaves no accessor method of
 ;; an earlier one (Bugs11 C9)
 (refused-class-leaves-no-accessor-method
  "(define gg 5)
(format #t \"~s~%\" (handler-case (begin (define-class <j> (<object>) (ok init-value: 1) (gg init-value: 1)) 'defined)
                    ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(format #t \"~s~%\" (map method-specializers (generic-function-methods ok)))
(format #t \"~s~%\" (handler-case <j> ((<error> condition: c) (format #f \"ERR: ~a\" c))))"
  "\"ERR: gg is defined both as a variable and as a generic function\"
()
\"ERR: the variable <j>@dylan-user has no value\"
")
)
