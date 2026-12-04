;;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;;
;;;; Test programs for the interactive implementation alone, in the form of
;;;; tests/codegen/cases.lisp: programs the manual allows but the compiler
;;;; to C rejects for what it does not support yet, so that they cannot
;;;; be among its cases.  tests/interpreter/run.lisp runs them with those.

(
 ;; A singleton of an <extended-float> is an extended float of its value,
 ;; before and after the dispatch cache holds the call (chapter 7).  (The
 ;; compiler to C takes only a constant or a class in a singleton
 ;; specializer, and an <extended-float> has no literal.)
 (extended-float-singleton-dispatch
  "(define e (as <extended-float> 1.5))
(define-method sx ((x (singleton e))) 'single)
(define-method sx ((x <object>)) 'other)
(define-method sy ((x (singleton e))) 'single)
(define-method sy ((x <object>)) 'other)
(define-method sz ((x (singleton 1.5)) (y (singleton e))) 'both)
(define-method sz (x y) 'other)
(print (list (sx (as <extended-float> 1.5)) (sx (as <extended-float> 2.5)) (sx 1.5)))
(print (list (sy (as <extended-float> 2.5)) (sy (as <extended-float> 1.5)) (sy 1.5)))
(print (list (sz 1.5 (as <extended-float> 1.5)) (sz (as <extended-float> 1.5) 1.5) (sz 1.5 1.5)))"
  "(single other other)
(other single other)
(both other other)
")
 ;; A module redefined may not come to use itself (chapter 5).  (The
 ;; compiler to C does not redefine modules.)
 (module-use-cycle
  "(define-module m1 (use dylan))
(define-module m2 (use dylan) (use m1))
(define-module m1 (use dylan) (use m2))
(print 'after)"
  ""
  :error "define-module: modules m1 use each other")
 ;; define-slot on a sealed class, a built-in one sealed from the start
 ;; included, is an error when it runs: a sealed class is read-only.  (The
 ;; compiler to C takes a class owner only of the program's own classes.)
 (define-slot-on-sealed-class
  "(define-method try (f)
  (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (define-slot <integer> tagx init-value: 7) 'defined)))
(print (try (method () (define-slot <pair> tagp init-value: 7) 'defined)))
(define-class <mine> (<object>))
(seal <mine>)
(print (try (method () (define-slot <mine> tagm init-value: 7) 'defined)))"
  "\"ERR: define-slot: the class is read-only: {the class <integer>}\"
\"ERR: define-slot: the class is read-only: {the class <pair>}\"
\"ERR: define-slot: the class is read-only: {the class <mine>}\"
")
 ;; (setter direct-superclasses) remakes a class (chapter 11): an instance
 ;; keeps the slots that survive, takes the new ones' initial values, and
 ;; dispatch follows the new superclasses.  (A static program cannot
 ;; change its classes: the compiler to C refuses it.)
 (set-direct-superclasses
  "(define-class <a> (<object>) (x init-value: 1))
(define-class <c> (<object>) (z init-value: 3))
(define-class <b> (<a>) (y init-value: 2))
(define-method describe ((o <a>)) \"an <a>\")
(define-method describe ((o <object>)) \"something\")
(define b (make <b>))
(print (list (x b) (describe b) (instance? b <a>)))
(set! (direct-superclasses <b>) (list <c>))
(print (direct-superclasses <b>))
(print (list (z b) (y b) (describe b) (instance? b <a>) (instance? b <c>)))"
  "(1 \"an <a>\" #t)
({the class <c>})
(3 2 \"something\" #f #t)
")
 ;; A sealed class is read-only (chapter 11), the built-in classes sealed
 ;; from the start included: its superclasses and slots cannot be changed.
 (sealed-class-not-remade
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <a> (<object>))
(print (try (method () (set! (direct-superclasses <integer>) (list <a>)))))
(print (instance? 5 <number>))
(print (try (method () (set! (direct-superclasses <pair>) (list <object>)))))
(define-class <e> (<object>) (s init-value: 1))
(define sd (aref (slot-descriptors <e>) 0))
(seal <e>)
(print (try (method () (remove-slot <e> sd))))
(print (try (method () (set! (direct-superclasses <e>) (list <a>)))))
(print (s (make <e>)))"
  "\"ERR: (setter direct-superclasses) -- class is read-only {the class <integer>}\"
#t
\"ERR: (setter direct-superclasses) -- class is read-only {the class <pair>}\"
\"ERR: remove-slot -- class is read-only {the class <e>}\"
\"ERR: (setter direct-superclasses) -- class is read-only {the class <e>}\"
1
")
 ;; add-slot's debug-name: names the descriptor it makes (chapter 11),
 ;; which otherwise prints with its getter's name, or #f.  (The compiler
 ;; to C has no add-slot.)
 (add-slot-debug-name
  "(define h (make <generic-function> required: 1 debug-name: 'hh))
(define-class <q4> (<object>))
(print (add-slot <q4> getter: h debug-name: 'dbg))
(print (add-slot <q4> getter: (make <generic-function> required: 1)))
(define-class <q8> (<q4>))
(print (slot-descriptors <q8>))"
  "{slot dbg}
{slot #f}
#({slot dbg} {slot #f})
")
 ;; A slot add-slot made is named in its errors as it prints: by its
 ;; debug-name:, or else its getter's name (Bugs07 L8)
 (add-slot-named-in-errors
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <c> (<object>))
(define gx (make <generic-function> required: 1 debug-name: 'gx))
(add-slot <c> getter: gx)
(print (try (method () (gx (make <c>)))))
(define-generic-function gy (x))
(add-slot <c> getter: gy)
(print (try (method () (gy (make <c>)))))
(define gz (make <generic-function> required: 1 debug-name: 'gz))
(add-slot <c> getter: gz debug-name: 'shown)
(print (try (method () (gz (make <c>)))))"
  "\"ERR: the slot gx is not initialized\"
\"ERR: the slot gy is not initialized\"
\"ERR: the slot shown is not initialized\"
")
 ;; An integer too large for the heap is the error "out of memory" at
 ;; once, which a handler catches (Bugs05 L4).  (The compiler to C has no
 ;; integers past 63 bits.)
 (integer-too-large-for-the-heap
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"~a\" c))))
(print (try (method () (ash 1 100000000000))))
(print (try (method () (expt 3 100000000000))))
(print (try (method () (ash 1 4611686018427387903))))
(print (try (method () (expt 2/3 -100000000000))))
(print (list (ash 1 -100000000000) (expt 1 100000000000) (expt -1 100000000001) (ash 1 100)))"
  "\"out of memory\"
\"out of memory\"
\"out of memory\"
\"out of memory\"
(0 1 -1 1267650600228229401496703205376)
")
 ;; expt of an exact complex and an integer is exact, as in Common Lisp
 ;; (chapter 14), and as <float> of a complex is no float (Bugs08 L10)
 (exact-complex-expt
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define z (make-rectangular 1 2))
(print (list (* z z) (expt z 2) (expt z 0) (expt z -1) (/ 1 z) (expt (make-rectangular 0 1) 4)))
(print (list (try (method () (as <float> z))) (try (method () (as <single-float> z)))))
(print (list (expt (make-rectangular 1/2 3) 3) (expt (make-rectangular 1.0 2) 2)))
(print (try (method () (expt (make-rectangular 2 3) 100000000000))))"
  "(#c(-3 4) #c(-3 4) 1 #c(1/5 -2/5) #c(1/5 -2/5) 1)
(\"ERR: as: #c(1 2) cannot be converted to {the class <float>}\" \"ERR: as: #c(1 2) cannot be converted to {the class <single-float>}\")
(#c(-107/8 -99/4) #c(-3.0 4.000000000000002))
\"ERR: out of memory\"
")
 ;; The library's classes keep their superclasses and the slots the
 ;; library gave them, on which its own errors depend; a program's class,
 ;; and a slot a program added, may still change (Bugs05 L6).  (The
 ;; compiler to C rejects these operations when compiling.)
 (library-classes-not-remade
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <a> (<object>))
(print (try (method () (set! (direct-superclasses <simple-error>) (list <a>)))))
(print (try (method () (remove-slot <simple-error> (aref (slot-descriptors <simple-error>) 0)))))
(print (try (method () (error \"still ~a\" 'catchable))))
(define-class <my-error> (<simple-error>))
(print (try (method () (set! (direct-superclasses <my-error>) (list <error>)))))
(print (instance? (make <my-error>) <simple-error>))
(define-generic-function extra (x))
(define sd (add-slot <simple-error> getter: extra init-value: 5))
(print (extra (make <simple-error>)))
(remove-slot <simple-error> sd)
(print (try (method () (extra (make <simple-error>)))))
(print (try (method () (error \"and ~a\" 'again))))"
  "\"ERR: (setter direct-superclasses) -- cannot remake a class of the library {the class <simple-error>}\"
\"ERR: remove-slot -- cannot remove a slot of the library {the class <simple-error>} {slot condition-format-string}\"
\"ERR: still catchable\"
({the class <error>})
#f
5
\"ERR: no applicable method for extra\"
\"ERR: and again\"
")
 ;; make of a <class> takes a symbol as its debug-name:, as make of a
 ;; <generic-function> does: anything else could not be printed (Bugs08
 ;; L12)
 (make-class-debug-name
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(print (try (method () (make <class> debug-name: \"point\"))))
(print (try (method () (make <class> debug-name: 5))))
(print (try (method () (format #f \"~a\" (make <class> debug-name: 'point)))))
(print (try (method () (format #f \"~a\" (make <class> debug-name: #f)))))"
  "\"ERR: make: debug-name: must be a symbol: \\\"point\\\"\"
\"ERR: make: debug-name: must be a symbol: 5\"
\"{the class point}\"
\"{the class anonymous class}\"
")
 ;; (setter direct-superclasses) is named so (Bugs08 L16)
 (setter-direct-superclasses-name
  "(print (setter direct-superclasses))
(print (handler-case (set! (direct-superclasses 5) 1) ((<error> condition: c) (format #f \"ERR: ~a\" c))))"
  "{the generic function (setter direct-superclasses)}
\"ERR: no applicable method for (setter direct-superclasses)\"
")
 ;; A class redefinition refused for an inconsistent precedence list
 ;; changes nothing (Bugs08 L1).  (The compiler to C does not redefine classes.)
 (refused-redefinition-precedence
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <a> (<object>))
(define-class <b> (<object>) (q init-value: 1))
(define-class <c> (<a> <b>))
(print (try (method () (define-class <b> (<a>) (q init-value: 1)) 'redefined)))
(print (direct-superclasses <b>))
(print (try (method () (all-superclasses <c>))))
(print (try (method () (q (make <c>)))))
(print (try (method () (instance? (make <c>) <b>))))"
  "\"ERR: inconsistent class precedence for <c>\"
({the class <object>})
({the class <c>} {the class <a>} {the class <b>} {the class <object>})
1
#t
")
 ;; A class redefinition refused for a subclass's slot changes nothing:
 ;; not the class, its instances nor its accessors (Bugs08 L1)
 (refused-redefinition-slot
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <a> (<object>) (x init-value: 1))
(define-class <b> (<a>) (y init-value: 2))
(define-class <c> (<b>) (z init-value: 3))
(define a (make <a>))
(define b (make <b>))
(define c (make <c>))
(print (try (method () (define-class <a> (<object>) (x init-value: 1) (w init-value: 4) (y init-value: 5 type: <integer>)) 'redefined)))
(print (try (method () (list (x a) (x b) (y b)))))
(print (try (method () (list (x c) (y c) (z c)))))
(print (try (method () (list (w a) (w b) (w c)))))
(print (try (method () (y a))))
(print (try (method () (list (x (make <c>)) (y (make <c>)) (z (make <c>))))))
(print (size (slot-descriptors <c>)))"
  "\"ERR: slot y: redefining an inherited slot must respecify its type:\"
(1 1 2)
(1 2 3)
\"ERR: no applicable method for w\"
\"ERR: no applicable method for y\"
(1 2 3)
3
")
 ;; (setter direct-superclasses) refused for a slot changes nothing
 ;; (Bugs08 L1).  (The compiler to C does not take it.)
 (refused-direct-superclasses
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <p> (<object>) (y init-value: 1 type: <integer>) (pz init-value: 9))
(define-class <b> (<object>) (y init-value: 2))
(define-class <c> (<b>) (cz init-value: 3))
(define b (make <b>))
(define c (make <c>))
(print (try (method () (set! (direct-superclasses <b>) (list <p>)) 'set)))
(print (direct-superclasses <b>))
(print (try (method () (list (y b) (y (make <b>))))))
(print (try (method () (list (y c) (cz c) (y (make <c>)) (cz (make <c>))))))
(print (try (method () (pz (make <c>)))))"
  "\"ERR: slot y: redefining an inherited slot must respecify its type:\"
({the class <object>})
(2 2)
(2 3 2 3)
\"ERR: no applicable method for pz\"
")
 ;; An init function that signals cancels a class redefinition; what it did
 ;; meanwhile to another class stays (Bugs08 L1)
 (redefinition-cancelled-by-init-function
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <a> (<object>) (x init-value: 1))
(define-class <z> (<object>))
(define a (make <a>))
(define n 0)
(print (try (method ()
              (define-class <a> (<object>) (x init-value: 1)
                (w init-function: (method ()
                                    (set! n (+ n 1))
                                    (handler-case (define-class <z> (<object>) (zz init-value: (error \"inner\")))
                                      ((<error> condition: c) 'caught))
                                    (define-slot <z> zw init-value: 5)
                                    (error \"init\"))))
              'redefined)))
(print (try (method () (x a))))
(print (try (method () (w a))))
(print (try (method () (list (x (make <a>)) (size (slot-descriptors <a>))))))
(print (try (method () (list n (size (slot-descriptors <z>)) (zw (make <z>))))))"
  "\"ERR: init\"
1
\"ERR: no applicable method for w\"
(1 1)
(1 1 5)
")
 ;; A class redefinition or (setter direct-superclasses) refused for a slot
 ;; inherited twice changes nothing (Bugs08 L1)
 (refused-redefinition-slot-inherited-twice
  "(define-method try (f) (handler-case (f) ((<error> condition: c) (format #f \"ERR: ~a\" c))))
(define-class <a> (<object>) (s init-value: 1))
(define-class <b> (<object>) (s init-value: 2))
(define-class <c> (<a>) (t init-value: 3))
(define c (make <c>))
(print (try (method () (define-class <c> (<a> <b>) (t init-value: 3)) 'redefined)))
(print (try (method () (list (s c) (t c) (s (make <c>)) (t (make <c>))))))
(print (try (method () (set! (direct-superclasses <c>) (list <b> <a>)) 'set)))
(print (try (method () (list (s c) (t c) (direct-superclasses <c>)))))"
  "\"ERR: <c> inherits two different definitions of the slot s, from <a> and <b>\"
(1 3 1 3)
\"ERR: <c> inherits two different definitions of the slot s, from <b> and <a>\"
(1 3 ({the class <a>}))
")
 ;; A program's own method in place of a slot's accessor, or on a class
 ;; below the slot's, stays when a class above is redefined or given other
 ;; superclasses, and when the slot goes; the class's own define-class
 ;; defines its slots' accessors anew.  freeze-methods on a getter leaves
 ;; the class open to subclasses (Bugs11 L1, L2)
 (accessor-methods-across-redefinition
  "(define-class <base> (<object>))
(define-class <mix> (<object>))
(define-class <a> (<base>) (y init-value: 2) (w init-value: 0))
(define-class <b> (<a>))
(define-method y ((o <a>)) 'mine)
(define-method (setter w) ((o <b>) v) (next-method o (* 2 v)))
(define-method w ((o <b>)) (list 'b (next-method)))
(define a (make <a>))
(define b (make <b>))
(define-method show () (set! (w a) 1) (set! (w b) 2) (list (y a) (y b) (w a) (w b) (size (generic-function-methods y))))
(print (show))
(define-class <base> (<object>) (extra init-value: 0))
(print (show))
(set! (direct-superclasses <a>) (list <base> <mix>))
(print (show))
(define-class <a> (<base>) (y init-value: 3) (w init-value: 0) (other init-value: 3))
(print (show))
(define-method y ((o <b>)) 'b-mine)
(define-class <a> (<base>) (w init-value: 0))
(print (list (y b) (w b) (map method-specializers (generic-function-methods y))))
(define-class <frozen> (<object>) (x init-value: 1))
(freeze-methods x <frozen>)
(define-class <under> (<frozen>))
(print (x (make <under>)))"
  "(mine mine 1 (b 4) 1)
(mine mine 1 (b 4) 1)
(mine mine 1 (b 4) 1)
(2 2 1 (b 4) 1)
(b-mine (b 4) (({the class <b>})))
1
")
 ;; A slot's accessor method that the program holds reads and writes its
 ;; slot after the class is redefined with its slots in other places, of
 ;; each allocation, and for an instance of a subclass (Bugs11 L3)
 (accessor-method-held-across-redefinition
  "(define-class <a> (<object>) (x init-value: 'x-val) (z init-value: 'z-val)
  (k allocation: class init-value: 'k-val) (e allocation: each-subclass init-value: 'e-val))
(define-class <b> (<a>) (w init-value: 'w-val))
(define a (make <a>))
(define b (make <b>))
(define get-z (find-method z (list <a>)))
(define set-z (find-method (setter z) (list <a> <object>)))
(define get-k (find-method k (list <a>)))
(define set-k (find-method (setter k) (list <a> <object>)))
(define get-e (find-method e (list <a>)))
(define-method show () (list (get-z a) (get-z b) (get-k a) (get-e a) (get-e b)))
(print (show))
(define-class <a> (<object>) (j allocation: class init-value: 'j-val) (k allocation: class init-value: 'k-val)
  (e2 allocation: each-subclass init-value: 'e2-val) (e allocation: each-subclass init-value: 'e-val)
  (z init-value: 'z-val) (x init-value: 'x-val))
(print (show))
(set-z a 'new-z)
(set-z b 'b-z)
(set-k a 'new-k)
(print (list (x a) (z a) (x b) (z b) (w b) (k a) (j a) (e2 a)))
(define-class <a> (<object>) (z init-value: 'z-val))
(print (list (get-z a) (get-z b)
             (handler-case (get-k a) ((<error>) 'no-k))))"
  "(z-val z-val k-val e-val e-val)
(z-val z-val k-val e-val e-val)
(x-val new-z x-val b-z w-val new-k j-val e2-val)
(new-z b-z no-k)
")
)
