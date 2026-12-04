module: dylan

;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;
;;; The library (CompilerPlan.md, Phase 8): the kernel.
;;;
;;; The library is written in Dylan, in the dylan module, on the C
;;; primitives of runtime/c (their names begin with %).  Every program is
;;; compiled with it.  Its files are read in the order of their names.
;;;
;;; This one: equality and magnitude comparison (chapter 9), the
;;; functional operations (chapter 17), and the generic functions make and
;;; as, whose methods the other files add.

;;; Equality and comparison (chapter 9).  =, /=, <, >, <= and >= are
;;; functions (methods, the manual says); to extend them, programs add
;;; methods to binary= and binary<.

(define-generic-function binary= (object1 object2))

(define-method binary= ((x <object>) (y <object>)) (id? x y))
;;; A program's own subclass of <number> is none of the library's numbers:
;;; its instances are = as objects are, by id?.
(define-method binary= ((x <number>) (y <number>))
  (if (and (%number? x) (%number? y)) (%number= x y) (id? x y)))

(define-generic-function binary< (object1 object2))

(define-method binary< ((x <real>) (y <real>)) (%number< x y))
(define-method binary< ((x <character>) (y <character>))
  (%number< (%character->integer x) (%character->integer y)))

;;; = is true if every argument is binary= to every other (chapter 9):
;;; each pair once, the earlier argument first -- the first with each of
;;; the others, then the second, and so on -- until a pair fails.  The
;;; #rest list is walked, not copied.
(define =
  (method (x y #rest more)
    (bind-methods ((each (a l)         ; A binary= to every one of L?
                     (cond ((id? l '()) #t)
                           ((binary= a (car l)) (each a (cdr l)))
                           (else: #f)))
                   (all (l)            ; Every pair of L?
                     (cond ((id? l '()) #t)
                           ((each (car l) (cdr l)) (all (cdr l)))
                           (else: #f))))
      (if (and (binary= x y) (each x more) (each y more)) (all more) #f))))

;;; The others compare their arguments pair by pair, left to right, until
;;; a pair fails: a loop down the #rest list, which is not copied.

(define /= (method (x y) (not (binary= x y))))

(define <
  (method (x y #rest more)
    (bind-methods ((through (a l)
                     (cond ((id? l '()) #t)
                           ((binary< a (car l)) (through (car l) (cdr l)))
                           (else: #f))))
      (if (binary< x y) (through y more) #f))))

(define >
  (method (x y #rest more)
    (bind-methods ((through (a l)
                     (cond ((id? l '()) #t)
                           ((binary< (car l) a) (through (car l) (cdr l)))
                           (else: #f))))
      (if (binary< y x) (through y more) #f))))

(define <=
  (method (x y #rest more)
    (bind-methods ((through (a l)
                     (cond ((id? l '()) #t)
                           ((binary< (car l) a) #f)
                           (else: (through (car l) (cdr l))))))
      (if (binary< y x) #f (through y more)))))

(define >=
  (method (x y #rest more)
    (bind-methods ((through (a l)
                     (cond ((id? l '()) #t)
                           ((binary< a (car l)) #f)
                           (else: (through (car l) (cdr l))))))
      (if (binary< x y) #f (through y more)))))

;;; The library compares the elements and keys a program gives it by
;;; these, which call a program's methods, as the operators do.  Its own
;;; counting and indexing does not (the compiler's *LIBRARY-ARITHMETIC*).
(define %element= (method (x y) (binary= x y)))
(define %element< (method (x y) (binary< x y)))

;;; The larger and the smaller of two numbers in the library's own
;;; counting: max and min (chapter 14) call a program's methods.
(define %max (method (x y) (if (binary< x y) y x)))
(define %min (method (x y) (if (binary< y x) y x)))

;;; =hash: = objects hash alike (chapter 9).  More methods with the
;;; collections.

(define-generic-function =hash (object))

(define-method =hash ((x <object>)) (%object-hash x))
(define-method =hash ((x <number>)) (%number-hash x))
;;; A character's is its code, which %string-hash relies on.  An
;;; instance of a program's subclass of <character> holds no code: it is
;;; = only to itself, as any object.
(define-method =hash ((c <character>))
  (if (%character? c) (%character->integer c) (%object-hash c)))

;;; Functional operations (chapter 17)

(define compose
  (method (function #rest more)
    (if (id? more '())
        function
        ;; The last function takes the arguments, each one before it the
        ;; value of the one after it, and FUNCTION's values are the
        ;; result.  LATER is the others, last first.
        (bind ((later (for ((l more (cdr l))
                            (r '() (cons (car l) r)))
                           ((id? l '()) r))))
          (method (#rest arguments)
            (bind-methods ((through (fs value)
                             (if (id? fs '())
                                 (function value)
                                 (through (cdr fs) ((car fs) value)))))
              (through (cdr later) (apply (car later) arguments))))))))

(define complement
  (method (predicate)
    (method (#rest arguments) (not (apply predicate arguments)))))

;;; disjoin and conjoin are like or and and (chapter 17): the last
;;; predicate's values are all answered.
(define disjoin
  (method (predicate #rest more)
    (bind ((predicates (cons predicate more)))
      (method (#rest arguments)
        (bind-methods ((try (ps)
                         (if (id? (cdr ps) '())
                             (apply (car ps) arguments)
                             (or (apply (car ps) arguments) (try (cdr ps))))))
          (try predicates))))))

(define conjoin
  (method (predicate #rest more)
    (bind ((predicates (cons predicate more)))
      (method (#rest arguments)
        (bind-methods ((try (ps)
                         (cond ((id? (cdr ps) '()) (apply (car ps) arguments))
                               ((apply (car ps) arguments) (try (cdr ps)))
                               (else: #f))))
          (try predicates))))))

(define curry
  (method (function #rest curried)
    (method (#rest arguments) (apply function (%list-append curried arguments)))))

(define rcurry
  (method (function #rest curried)
    (method (#rest arguments) (apply function (%list-append arguments curried)))))

(define always
  (method (object)
    (method (#rest arguments) object)))

;;; make (chapter 6).  The method on <class> makes an instance of a class
;;; the program defines; the built-in collection classes have methods on
;;; their singletons.

(define-generic-function make (class #rest init-arguments))

(define-method make ((class <class>) #rest init-arguments)
  ;; The manual's abstract classes of conditions, and <stream>, have
  ;; methods of their own that refuse them; so does this one, for a
  ;; program's method on one that calls next-method (Bugs10 B19).
  (when (or (id? class <condition>) (id? class <serious-condition>) (id? class <error>)
            (id? class <warning>) (id? class <restart>) (id? class <stream>))
    (%abstract class))
  (apply %make class init-arguments))

;;; <singleton> is instantiable (chapter 11): (make <singleton> object: x)
;;; is (singleton x).

(define-method make ((class (singleton <singleton>)) #key (object %no-default))
  (when (id? object %no-default)
    (error "make: a <singleton> needs object:"))
  (singleton object))

;;; So is <generic-function> (chapter 10), though in a static program one
;;; made at run time has no methods, and none can be added.

;;; rest?: and key?: are what function-arguments tells of it (chapter 10);
;;; key? may be, as in the interactive implementation, the keys themselves:
;;; a list of them is checked, as there, to hold keywords only.  Any other
;;; true value, another sequence included, is #key alone, as there.
(define-method make ((class (singleton <generic-function>)) #key (required %no-default)
                     debug-name rest? key?)
  (unless (and (%instance? required <integer>) (not (negative? required)))
    (error "make: a <generic-function> needs required:, an integer not below 0"))
  (when (%instance? key? <pair>)
    (bind-methods ((check (l)
                     (unless (id? l '())
                       (unless (%instance? (car l) <keyword>)
                         (error "invalid keywords" key?))
                       (check (cdr l)))))
      (check key?)))
  (%make-generic-function required debug-name (if rest? #t #f)
                          (cond ((not key?) #f)
                                ((%instance? key? <list>) key?)
                                (else: '()))))

;;; initialize (chapter 6).  Its method on <object>, which does nothing,
;;; is the compiler's own.

(define-generic-function initialize (instance #rest init-arguments))

;;; shallow-copy: a new object with the same contents.

(define-generic-function shallow-copy (object))

;;; Chapter 11: the copy is made by calling make on the class-for-copy of
;;; the object.  That is most often the object's own class, and the copy
;;; then has all its slot values; another class's instance gets the values
;;; of the instance slots the two classes share.
(define-method shallow-copy ((x <object>))
  (bind ((class (%library-class-for-copy x)))
    (if (id? class (%object-class x))
        (%shallow-copy x)
        (%copy-shared-slots x (make class)))))

(define-method %copy-shared-slots (from to)
  ;; The descriptors' vectors are walked here, not by do and member?,
  ;; whose methods a program may add (Bugs02 B10).
  (bind ((shared (%slot-descriptors (%object-class to)))
         (own (%slot-descriptors (%object-class from))))
    (bind-methods ((shared? (sd i)
                     (and (binary< i (%vector-size shared))
                          (or (id? (%vector-element shared i) sd) (shared? sd (binary+ i 1))))))
      (dotimes (i (%vector-size own))
        (bind ((sd (%vector-element own i)))
          (when (and (id? (%slot-allocation sd) 'instance)
                     (shared? sd 0)
                     (%slot-initialized? from (%slot-getter sd)))
            (%slot-value-setter to sd (%slot-value from sd))))))
    to))

;;; as: conversions (chapters 12, 15 and 16).  An object is already as
;;; anything it is an instance of.

(define-generic-function as (class object))

(define-method as ((class <class>) object)
  (if (%instance? object class)
      object
      (error "as: ~s cannot be converted to ~s" object class)))

;;; A marker no program can see, for "no argument given".

(define %no-default (cons #f #f))

;;; Another, which a handler-case's handler exits with before the body of
;;; its clause (compiler/front/macros.lisp).

(define %handled (cons #f #f))

;;; Slot descriptors (chapter 11): the rest are the runtime's.
(define-generic-function (setter slot-value) (instance slot-descriptor new-value))
(define-method (setter slot-value) (instance slot-descriptor new-value)
  (%slot-value-setter instance slot-descriptor new-value))


;;; The manual's generic functions of chapters 10 and 11 that the runtime
;;; writes in C: each has one method, which calls the primitive.  A program
;;; may add methods; while it adds none, the compiler calls the primitive
;;; (compiler/backend/primitives.lisp, *primitive-generics*).  The
;;; library itself calls the primitives.

(define-generic-function object-class (object))
(define-method object-class (object) (%object-class object))
(define-generic-function instance? (object type))
(define-method instance? (object type) (%instance? object type))
(define-generic-function subclass? (class-1 class-2))
(define-method subclass? (class-1 class-2) (%subclass? class-1 class-2))
;;; seal and make-read-only (chapters 10 and 11) have methods for what
;;; they take, as in the interactive implementation.
(define-generic-function seal (class))
(define-method seal ((class <class>)) (%seal class))
(define-generic-function make-read-only (object))
(define-method make-read-only ((class <class>)) (%make-read-only class))
(define-method make-read-only ((g <generic-function>)) (%make-read-only g))
(define-generic-function all-superclasses (class))
(define-method all-superclasses (class) (%all-superclasses class))
(define-generic-function direct-superclasses (class))
(define-method direct-superclasses (class) (%direct-superclasses class))
(define-generic-function direct-subclasses (class))
(define-method direct-subclasses (class) (%direct-subclasses class))
(define-generic-function generic-function-methods (generic-function))
(define-method generic-function-methods (generic-function) (%generic-function-methods generic-function))
(define-generic-function method-specializers (m))
(define-method method-specializers (m) (%method-specializers m))
(define-generic-function applicable-method? (function #rest sample-arguments))
(define-method applicable-method? (function #rest sample-arguments) (apply %applicable-method? function sample-arguments))
(define-generic-function sorted-applicable-methods (generic-function #rest sample-arguments))
(define-method sorted-applicable-methods (generic-function #rest sample-arguments) (apply %sorted-applicable-methods generic-function sample-arguments))
(define-generic-function find-method (generic-function specializers))
(define-method find-method (generic-function specializers) (%find-method generic-function specializers))
(define-generic-function function-arguments (function))
(define-method function-arguments (function) (%function-arguments function))
(define-generic-function slot-getter (slot-descriptor))
(define-method slot-getter (slot-descriptor) (%slot-getter slot-descriptor))
(define-generic-function slot-setter (slot-descriptor))
(define-method slot-setter (slot-descriptor) (%slot-setter slot-descriptor))
(define-generic-function slot-type (slot-descriptor))
(define-method slot-type (slot-descriptor) (%slot-type slot-descriptor))
(define-generic-function slot-allocation (slot-descriptor))
(define-method slot-allocation (slot-descriptor) (%slot-allocation slot-descriptor))
(define-generic-function init-value (slot-descriptor))
(define-method init-value (slot-descriptor) (%init-value slot-descriptor))
(define-generic-function init-function (slot-descriptor))
(define-method init-function (slot-descriptor) (%init-function slot-descriptor))
(define-generic-function init-keyword (slot-descriptor))
(define-method init-keyword (slot-descriptor) (%init-keyword slot-descriptor))
(define-generic-function slot-value (instance slot-descriptor))
(define-method slot-value (instance slot-descriptor) (%slot-value instance slot-descriptor))
(define-generic-function slot-initialized? (instance getter))
(define-method slot-initialized? (instance getter) (%slot-initialized? instance getter))
(define-generic-function slot-descriptor (instance getter))
(define-method slot-descriptor (instance getter) (%slot-descriptor instance getter))
(define-generic-function slot-descriptors (class))
(define-method slot-descriptors ((class <class>)) (%slot-descriptors class))
