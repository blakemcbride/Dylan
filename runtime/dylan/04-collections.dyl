module: dylan

;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;
;;; Collections (chapter 12): the protocol, and the default methods that
;;; work for any collection through it.  The concrete classes are in the
;;; files after this one.

;;; Small helpers on lists, which the generic functions below are built
;;; on (and so must not use).

(define %list-map
  (method (f l)
    (if (id? l '()) '() (cons (f (car l)) (%list-map f (cdr l))))))

(define %list-map2
  (method (f l1 l2)
    (if (or (id? l1 '()) (id? l2 '()))
        '()
        (cons (f (car l1) (car l2)) (%list-map2 f (cdr l1) (cdr l2))))))

(define %list-every?
  (method (f l)
    (cond ((id? l '()) #t)
          ((f (car l)) (%list-every? f (cdr l)))
          (else: #f))))

(define %list-reverse
  (method (l)
    (bind-methods ((loop (l r) (if (id? l '()) r (loop (cdr l) (cons (car l) r)))))
      (loop l '()))))

(define %list-length
  (method (l)
    (bind-methods ((loop (l n) (if (id? l '()) n (loop (cdr l) (binary+ n 1)))))
      (loop l 0))))

;;; The library's own lists are walked by these, not by the generic
;;; functions, whose methods a program may add or replace (Bugs02 B10).
(define %list-choose
  (method (f l)
    (bind-methods ((loop (l r)
                     (cond ((id? l '()) (%list-reverse r))
                           ((f (car l)) (loop (cdr l) (cons (car l) r)))
                           (else: (loop (cdr l) r)))))
      (loop l '()))))

;;; A fresh list of A's elements, then B itself
(define %list-append
  (method (a b)
    (bind-methods ((loop (l r) (if (id? l '()) r (loop (cdr l) (cons (car l) r)))))
      (loop (%list-reverse a) b))))

(define %list-any?
  (method (f l)
    (cond ((id? l '()) #f)
          ((f (car l)) #t)
          (else: (%list-any? f (cdr l))))))

;;; Whether F is true of an element of the collection C, walked by its
;;; iteration protocol, not by any?, as far as the first such: C may be
;;; unbounded
(define %collection-any?
  (method (f c)
    (for ((state (%initial-state c) (%next-state c state)))
         ((or (not state) (f (%current-element c state))) (if state #t #f)))))

;;; F of each pair of elements of two lists of one length
(define %list-every2?
  (method (f l1 l2)
    (cond ((id? l1 '()) #t)
          ((f (car l1) (car l2)) (%list-every2? f (cdr l1) (cdr l2)))
          (else: #f))))

(define %list-reduce
  (method (f init l)
    (if (id? l '()) init (%list-reduce f (f init (car l)) (cdr l)))))

;;; The pair of ALIST whose head is id? to KEY, or #f
(define %list-find-pair
  (method (key alist)
    (cond ((id? alist '()) #f)
          ((id? (car (car alist)) key) (car alist))
          (else: (%list-find-pair key (cdr alist))))))

;;; The iteration protocol

(define-generic-function initial-state (collection))
(define-generic-function next-state (collection state))
(define-generic-function current-element (collection state))
(define-generic-function (setter current-element) (collection state new-value))
(define-generic-function current-key (collection state))
(define-generic-function final-state (collection))
(define-generic-function previous-state (collection state))

;;; The library reads a collection of one of its own classes, but a list,
;;; by its own iteration protocol, not by a program's methods on these
;;; generic functions, as the interactive implementation does (Bugs02
;;; B10, Bugs09 B1): a direct instance of one of the classes below by the
;;; bodies of the library's methods for its class (07-vectors.dyl to
;;; 13-arrays.dyl), or the error that no method applies where the library
;;; has none; any other collection, a list included, by the generic
;;; function.  These are what the library calls.
(define %vector-class?
  (method (k)
    (or (id? k <simple-object-vector>) (id? k <byte-string>) (id? k <unicode-string>))))

(define %initial-state
  (method (c)
    (bind ((k (%object-class c)))
      (cond ((%vector-class? k) (%vector-initial-state c))
            ((or (id? k <stretchy-vector>) (id? k <deque>)) (if (zero? (%count c)) #f 0))
            ((id? k <range>) (if (%range-index? c 0) 0 #f))
            ((id? k <table>) (%table-from c 0))
            ((id? k <%general-array>) (if (zero? (%vector-size (%data c))) #f 0))
            (else: (initial-state c))))))

(define %next-state
  (method (c state)
    (bind ((k (%object-class c)))
      (cond ((%vector-class? k) (%vector-next-state c state))
            ((or (id? k <stretchy-vector>) (id? k <deque>))
             (bind ((j (binary+ state 1))) (if (binary< j (%count c)) j #f)))
            ((id? k <range>)
             (bind ((j (binary+ state 1)) (n (%size c)))
               (if (or (not n) (binary< j n)) j #f)))
            ((id? k <table>) (%table-next c state))
            ((id? k <%general-array>)
             (bind ((j (binary+ state 1))) (if (binary< j (%vector-size (%data c))) j #f)))
            (else: (next-state c state))))))

(define %current-element
  (method (c state)
    (bind ((k (%object-class c)))
      (cond ((%vector-class? k) (%vector-element c state))
            ((id? k <stretchy-vector>)
             (%stretchy-check c state)
             (%vector-element (%data c) state))
            ((id? k <deque>) (%deque-element c state %no-default))
            ((id? k <range>) (%range-element c state))
            ((id? k <table>) (cdr (car (cdr state))))
            ((id? k <%general-array>) (%vector-element (%data c) state))
            (else: (current-element c state))))))

(define %current-element-setter
  (method (c state new-value)
    (bind ((k (%object-class c)))
      (cond ((%vector-class? k) (%vector-element-setter c state new-value))
            ((id? k <stretchy-vector>)
             (%stretchy-check c state)
             (%vector-element-setter (%data c) state new-value))
            ((id? k <deque>) (%deque-element-setter c state new-value))
            ((id? k <range>) (error "no applicable method for (setter current-element)"))
            ((id? k <table>) (%set-cdr! (car (cdr state)) new-value))
            ((id? k <%general-array>) (%vector-element-setter (%data c) state new-value))
            (else: (set! (current-element c state) new-value))))))

(define %current-key
  (method (c state)
    (bind ((k (%object-class c)))
      (cond ((or (%vector-class? k) (id? k <stretchy-vector>)) state)
            ((or (id? k <deque>) (id? k <range>)) (error "no applicable method for current-key"))
            ((id? k <table>) (car (car (cdr state))))
            ((id? k <%general-array>) (%general-array-key c state))
            (else: (current-key c state))))))

(define-generic-function copy-state (collection state))
(define-method copy-state ((c <collection>) state) state)

;;; Keys

(define-generic-function key-sequence (collection))

;;; In the order of iteration: chapter 12 says a collection stable under
;;; iteration gives its keys in its natural order.  (The chapter's sample
;;; method, which conses them up, would reverse them.)
(define-method key-sequence ((c <explicit-key-collection>))
  (for ((state (%initial-state c) (%next-state c state))
        (keys '() (cons (%current-key c state) keys)))
       ((not state) (%list-reverse keys))))

(define-method key-sequence ((c <sequence>))
  (bind ((n (%library-size c)))
    (if n (%range 0 n #f 1 #f) (%range 0 #f #f 1 #f))))

;;; key-sequence as the library answers it of its own collections, not by
;;; a program's key-sequence method (Bugs08 B6); of any other collection,
;;; key-sequence itself.
(define %library-key-sequence
  (method (c)
    (bind ((class (%object-class c)))
      (cond ((id? class <table>) (%table-keys c))
            ((or (id? class <pair>) (id? class <empty-list>) (id? class <range>)
                 (id? class <deque>) (%library-vector? c))
             (bind ((n (%library-size c)))
               (if n (%range 0 n #f 1 #f) (%range 0 #f #f 1 #f))))
            ;; An array's keys are vectors of its indexes (Bugs09 B3)
            ((id? class <%general-array>)
             (for ((state (%initial-state c) (%next-state c state))
                   (keys '() (cons (%current-key c state) keys)))
                  ((not state) (%list-reverse keys))))
            (else: (key-sequence c))))))

;;; The index a sequence's key denotes, or #f.  The default element below
;;; finds a key with = (chapter 12), so a float = to an integer denotes
;;; that integer, whatever the sequence.
(define %index-key
  (method (key)
    (cond ((%instance? key <integer>) key)
          ((and (%instance? key <float>) (binary< -1.0 key) (binary< key 1.0e15))
           ;; Integral only if M * 2^E has no fraction: a tiny float's
           ;; denominator is not formed, which would overflow.
           (bind ((m e (%float-decode key)))
             (and (not (%number< e 0)) (%ash m e))))
          (else: #f))))

(define-generic-function element (collection key #key default))

(define-method element ((c <explicit-key-collection>) key #key (default %no-default))
  (for ((state (%initial-state c) (%next-state c state)))
       ((or (not state) (= (%current-key c state) key))
        (cond (state (%current-element c state))
              ((id? default %no-default) (error "element: there is no element for the key ~s" key))
              (else: default)))))

;;; A key that denotes no index (%INDEX-KEY), or a negative one, has no
;;; element, with no walk of the sequence.
(define %sequence-element
  (method (c key default)
    (bind ((index (%index-key key)))
      (for ((state (and index (not (negative? index)) (%initial-state c))
                   (%next-state c state))
            (k 0 (binary+ k 1)))
           ((or (not state) (binary= k index))
            (cond (state (%current-element c state))
                  ((id? default %no-default) (error "element: there is no element at the index ~s" key))
                  (else: default)))))))

(define-method element ((c <sequence>) key #key (default %no-default))
  (%sequence-element c key default))

;;; A vector is an array too, so an explicit-key collection, but its keys
;;; are its indexes: one of a program's class is found as any sequence's,
;;; as the interpreter finds it.  (The library's vectors have their own.)
(define-method element ((v <vector>) key #key (default %no-default))
  (%sequence-element v key default))

(define-generic-function (setter element) (collection key new-value))

(define-method (setter element) ((c <mutable-explicit-key-collection>) key new-value)
  (for ((state (%initial-state c) (%next-state c state)))
       ((or (not state) (= (%current-key c state) key))
        (if state
            (%current-element-setter c state new-value)
            (error "element: there is no element for the key ~s" key)))))

(define %sequence-element-setter
  (method (c key new-value)
    (bind ((index (%index-key key)))
      (for ((state (and index (not (negative? index)) (%initial-state c))
                   (%next-state c state))
            (k 0 (binary+ k 1)))
           ((or (not state) (binary= k index))
            (if state
                (%current-element-setter c state new-value)
                (error "element: there is no element at the index ~s" key)))))))

(define-method (setter element) ((c <mutable-sequence>) key new-value)
  (%sequence-element-setter c key new-value))

(define-method (setter element) ((v <vector>) key new-value)
  (%sequence-element-setter v key new-value))

;;; Size and the like

(define-generic-function size (collection))
(define-method size ((c <collection>))
  (for ((state (%initial-state c) (%next-state c state))
        (n 0 (binary+ n 1)))
       ((not state) n)))

;;; The library's own size and element.  A program may add methods to
;;; size, element and (setter element) for the library's classes, but they
;;; change only its own calls of them (and of first, second and third,
;;; which call element: design note 28).  The library's functions read a
;;; collection of one of its own classes as the library defines it, and
;;; one of the program's classes through the generic functions.  The
;;; methods for the library's classes are with the classes; those for a
;;; class a program may subclass first check that the object is a direct
;;; instance.
(define-generic-function %library-size (collection))
(define-method %library-size ((c <object>)) (size c))

(define-generic-function %library-element (collection key default))
(define-method %library-element ((c <object>) key default)
  (if (id? default %no-default) (element c key) (element c key default: default)))

(define-generic-function %library-element-setter (collection key new-value))
(define-method %library-element-setter ((c <object>) key new-value)
  (set! (element c key) new-value))

(define-generic-function empty? (collection))
(define-method empty? ((c <collection>)) (not (%initial-state c)))

(define-generic-function class-for-copy (object))
(define-method class-for-copy ((x <object>)) (%object-class x))

;;; class-for-copy as the library answers it of a collection of one of its
;;; own classes, not by a program's method (Bugs02 B10, Bugs09 B5): a
;;; list's and a range's is <list>, any other's its class; of anything
;;; else, class-for-copy itself.  The library's copies ask this.
(define %library-class-for-copy
  (method (x)
    (bind ((k (%object-class x)))
      (cond ((or (id? k <pair>) (id? k <empty-list>) (id? k <range>)) <list>)
            ((or (%vector-class? k) (id? k <stretchy-vector>) (id? k <deque>)
                 (id? k <table>) (id? k <%general-array>))
             k)
            (else: (class-for-copy x))))))

;;; A new collection of CLASS holding the elements of the list ELEMENTS.
;;; It must be of the class (chapter 12): no <empty-list> holds elements,
;;; and no <pair> is empty.

;;; <string> has no direct instances: a string of characters that do not
;;; all fit in eight bits is a <unicode-string>, any other a <byte-string>
;;; (chapter 12).

(define %wide-character?
  (method (x)
    (and (%instance? x <character>) (binary< 255 (%character->integer x)))))

(define %from-list
  (method (class elements)
    (if (%subclass? class <list>)
        (if (%instance? elements class)
            elements
            (error "as: ~s cannot be converted to ~s" elements class))
        (bind ((result (%make-sized (if (and (id? class <string>)
                                             (not (%list-every? (method (e) (not (%wide-character? e)))
                                                                elements)))
                                        <unicode-string>
                                        class)
                                    (%list-length elements))))
          ;; One of the library's own as it fills one, not by a program's
          ;; methods on the iteration protocol (Bugs08 B6)
          (if (or (%library-vector? result) (id? (%object-class result) <deque>))
              (for ((l elements (cdr l)) (i 0 (binary+ i 1)))
                   ((id? l '()) result)
                (%library-element-setter result i (car l)))
              (for ((state (%initial-state result) (%next-state result state))
                    (l elements (cdr l)))
                   ((or (not state) (id? l '())) result)
                (%current-element-setter result state (car l))))))))

;;; Mapping (chapter 12, "Collection Alignment").  Sequences are walked
;;; together; any other collections are aligned by the intersection of
;;; their keys.  FUNCTION is called with the list of each group's
;;; elements.

(define %each-group
  (method (collections function)
    (if (%list-every? (method (c) (%instance? c <sequence>)) collections)
        (bind-methods ((loop (states)
                         (when (%list-every? (method (s) s) states)
                           (function (%list-map2 %current-element collections states))
                           (loop (%list-map2 %next-state collections states)))))
          (loop (%list-map %initial-state collections)))
        ;; In increasing order if the first is a sequence, whichever
        ;; collection's keys bound them, as the interpreter visits them
        ;; (The keys' list by its pairs, not by a program's methods on
        ;; the iteration protocol: for-each would call them, Bugs09 B1)
        (for ((keys (%aligned-keys collections) (cdr keys)))
             ((id? keys '()) #f)
          (bind ((key (car keys)))
            (function (%list-map (method (c) (%library-element c key %no-default)) collections)))))))

;;; Whether each of COLLECTIONS is a sequence, which for-each walks with
;;; the others in step (compiler/front/macros.lisp)
(define %sequences?
  (method (#rest collections)
    (%list-every? (method (c) (%instance? c <sequence>)) collections)))

;;; The keys at which for-each visits COLLECTIONS, not all sequences, as a
;;; list: those they share, in increasing order if the first is a
;;; sequence, as the interpreter visits them.
(define %aligned-keys
  (method (collections)
    ;; The keys as the library reads them, sorted by the library's own
    ;; sort, not by as and sort, whose methods a program may add (Bugs02
    ;; B10)
    (bind ((keys (%sequence-list (%common-keys collections))))
      (if (%instance? (car collections) <sequence>)
          (bind ((v (%make-vector (%list-length keys) #f)))
            (for ((l keys (cdr l)) (i 0 (binary+ i 1)))
                 ((id? l '()))
              (%vector-element-setter v i (car l)))
            (bind ((sorted (%sort-vector v binary<)))
              (for ((i (binary- (%vector-size sorted) 1) (binary- i 1))
                    (l '() (cons (%vector-element sorted i) l)))
                   ((binary< i 0) l))))
          keys))))

;;; Keys are matched with =: a key-sequence is made afresh, and the keys
;;; of an array, or of a table keyed by lists or strings, are not id? to
;;; another's.  A key sequence of known size goes first, since the
;;; intersection walks its first argument, and an unbounded range's would
;;; not end.
(define %common-keys
  (method (collections)
    (bind ((pairs (%list-map (method (c) (cons c (%library-key-sequence c))) collections))
           (bounded (%list-choose (method (p) (%library-size (cdr p))) pairs))
           (unbounded (%list-choose (method (p) (not (%library-size (cdr p)))) pairs))
           (ordered (%list-append bounded unbounded)))
      ;; A table of the library's own class is asked for each key, by its
      ;; hash, which is matching with = as intersection does, in time
      ;; linear in the keys, not quadratic.  The keys so far are then of a
      ;; bounded collection, which goes before it.
      (bind-methods ((loop (keys more)
                       (if (id? more '())
                           keys
                           (bind ((c (car (car more))))
                             (loop (if (id? (%object-class c) <table>)
                                       (%list-choose (method (k) (%table-find c k))
                                                     (%sequence-list keys))
                                       (%library-intersection keys (cdr (car more)) =))
                                   (cdr more))))))
        (loop (cdr (car ordered)) (cdr ordered))))))

(define-generic-function do (procedure collection #rest more-collections))

(define-method do ((f <function>) (c <collection>) #rest more)
  (if (id? more '())
      (for ((state (%initial-state c) (%next-state c state)))
           ((not state) #f)
        (f (%current-element c state)))
      (%each-group (cons c more) (method (arguments) (apply f arguments))))
  #f)

(define-generic-function map (procedure collection #rest more-collections))

(define-method map ((f <function>) (c <collection>) #rest more)
  (%check-some-bounded "map" (cons c more))
  (%map-as (%library-class-for-copy c) f (cons c more)))

(define-generic-function map-as (class procedure collection #rest more-collections))

(define-method map-as ((class <class>) (f <function>) (c <collection>) #rest more)
  (%check-some-bounded "map-as" (cons c more))
  (%map-as class f (cons c more)))

;;; map-as, which map and as call, not the generic function, whose
;;; methods a program may add (Bugs02 B10)
(define %map-as
  (method (class f collections)
    ;; Chapter 12: CLASS must be a subclass of <mutable-collection>
    (unless (%subclass? class <mutable-collection>)
      (error "map-as: the class is not a mutable collection: ~s" class))
    ;; A vector is a sequence, though also (as an array) an explicit-key
    ;; collection: sequences first.
    (if (not (%subclass? class <sequence>))
        (bind ((result (if (and (%subclass? class <array>) (%instance? (car collections) <array>))
                           ;; An array is made with its dimensions
                           (%make-array (dimensions (car collections)) #f)
                           (%make-empty class))))
          (for ((keys (%aligned-keys collections) (cdr keys)))
               ((id? keys '()))
            (bind ((key (car keys)))
              (%library-element-setter
               result key
               (apply f (%list-map (method (c) (%library-element c key %no-default)) collections)))))
          result)
        (bind ((results '()))
          (%each-group collections
                       (method (arguments) (set! results (cons (apply f arguments) results))))
          (%from-list class (%list-reverse results))))))

(define-generic-function map-into (mutable-collection procedure collection #rest more-collections))

(define-method map-into ((target <mutable-collection>) (f <function>) (c <collection>) #rest more)
  (bind ((collections (cons c more)))
    (if (and (%instance? target <sequence>)
             (%list-every? (method (c) (%instance? c <sequence>)) collections))
        ;; Chapter 12 (map-into1): each value is stored before the
        ;; procedure is called for the next, so the procedure sees the
        ;; elements already replaced when TARGET is also a source.  The
        ;; walk stops when TARGET or any source runs out: the sources may
        ;; be unbounded.
        (for ((state (%initial-state target) (%next-state target state))
              (states (%list-map %initial-state collections)
                      (%list-map2 %next-state collections states)))
             ((or (not state) (not (%list-every? (method (s) s) states))) target)
          (%current-element-setter target state (apply f (%list-map2 %current-element collections states))))
        ;; The target's keys aligned with the sources' as theirs are, as
        ;; in the interpreter: a table's asked of each key, not by
        ;; intersection and member? (Bugs02 B10)
        (bind ((keys (%common-keys (cons target collections))))
          (for ((keys keys (cdr keys)))
               ((id? keys '()))
            (bind ((key (car keys)))
              (%library-element-setter
               target key
               (apply f (%list-map (method (c) (%library-element c key %no-default)) collections)))))
          target))))

(define-generic-function any? (procedure collection #rest more-collections))

(define-method any? ((f <function>) (c <collection>) #rest more)
  (bind-exit (return)
    (if (id? more '())
        (for ((state (%initial-state c) (%next-state c state)))
             ((not state) #f)
          (bind ((v (f (%current-element c state))))
            (when v (return v))))
        (%each-group (cons c more)
                     (method (arguments)
                       (bind ((v (apply f arguments)))
                         (when v (return v))))))
    #f))

(define-generic-function every? (procedure collection #rest more-collections))

(define-method every? ((f <function>) (c <collection>) #rest more)
  (bind-exit (return)
    (if (id? more '())
        (for ((state (%initial-state c) (%next-state c state)))
             ((not state) #f)
          (unless (f (%current-element c state)) (return #f)))
        (%each-group (cons c more)
                     (method (arguments)
                       (unless (apply f arguments) (return #f)))))
    #t))

(define-generic-function reduce (procedure initial-value collection))

;;; F is called on each element before the next state is found, as each
;;; iteration of the library does.
(define-method reduce ((f <function>) initial-value (c <collection>))
  (bind ((value initial-value))
    (for ((state (%initial-state c) (%next-state c state)))
         ((not state) value)
      (set! value (f value (%current-element c state))))))

(define-generic-function reduce1 (procedure collection))

(define-method reduce1 ((f <function>) (c <collection>))
  (bind ((state (%initial-state c)))
    (unless state (error "reduce1: the collection is empty"))
    (bind ((value (%current-element c state)))
      (for ((state (%next-state c state) (%next-state c state)))
           ((not state) value)
        (set! value (f value (%current-element c state)))))))

(define-generic-function member? (value collection #key test))

(define-method member? (value (c <collection>) #key (test id?))
  (%collection-member? value c test))

(define %collection-member?
  (method (value c test)
    (for ((state (%initial-state c) (%next-state c state)))
         ((or (not state) (test value (%current-element c state)))
          (if state #t #f)))))

(define-generic-function find-key (collection procedure #key skip failure))

;;; PROCEDURE is called once on each element, until one is found
(define-method find-key ((c <collection>) (f <function>) #key (skip 0) (failure #f))
  (bind ((sequence? (%instance? c <sequence>)))
    (bind-exit (return)
      (for ((state (%initial-state c) (%next-state c state))
            (index 0 (binary+ index 1)))
           ((not state) failure)
        (when (f (%current-element c state))
          ;; A skip below 1 skips none
          (if (not (binary< 0 skip))
              (return (if sequence? index (%current-key c state)))
              (set! skip (binary- skip 1))))))))

(define-generic-function replace-elements! (mutable-collection predicate new-value-fn #key count))

(define-method replace-elements! ((c <mutable-collection>) (predicate <function>)
                                  (new-value-fn <function>) #key count)
  ;; A count below 1 replaces none
  (for ((state (%initial-state c) (%next-state c state))
        (left count left))
       ((or (not state) (and left (not (binary< 0 left)))) c)
    (bind ((e (%current-element c state)))
      (when (predicate e)
        (%current-element-setter c state (new-value-fn e))
        (when left (set! left (binary- left 1)))))))

;;; START and END must be indexes of the sequence S, END exclusive and not
;;; before START; MESSAGE reports them if not.
(define %check-start-end
  (method (message s start end)
    (bind ((n (%library-size s)))
      (when (or (not (%instance? start <integer>)) (negative? start)
                (and n (binary< n start))
                (and end (or (not (%instance? end <integer>)) (binary< end start)
                             (and n (binary< n end)))))
        (error message s start end)))))

(define-generic-function fill! (mutable-collection value #key start end))

(define-method fill! ((c <mutable-collection>) value #key (start 0) end)
  (when (%instance? c <sequence>)
    (%check-start-end "fill!: bad start: or end: for ~s: ~s ~s" c start end))
  (if (%instance? c <sequence>)
      (for ((state (%initial-state c) (%next-state c state))
            (index 0 (binary+ index 1)))
           ((or (not state) (and end (not (binary< index end)))) c)
        (unless (binary< index start)
          (%current-element-setter c state value)))
      (for ((state (%initial-state c) (%next-state c state)))
           ((not state) c)
        (%current-element-setter c state value))))

;;; Equality (chapter 9): collections are = when they have the same keys
;;; and the elements of the same key are =.

(define-method binary= ((x <collection>) (y <collection>))
  (and (= (%library-size x) (%library-size y))
       ;; A default no element of Y can be.  (%no-default is element's
       ;; own mark for no default, which signals an error.)
       (bind ((absent (list #f)))
         (not (%list-any?
               (method (key)
                 (bind ((other (%library-element y key absent)))
                   (or (id? other absent) (not (= (%library-element x key %no-default) other)))))
               (%sequence-list (%library-key-sequence x)))))))

(define-method binary= ((x <sequence>) (y <sequence>))
  (bind-exit (return)
    (for ((sx (%initial-state x) (%next-state x sx))
          (sy (%initial-state y) (%next-state y sy)))
         ((or (not sx) (not sy)) (and (not sx) (not sy)))
      (unless (= (%current-element x sx) (%current-element y sy))
        (return #f)))))

;;; Collections that are = have = keys and elements, whatever their
;;; classes -- a string and a vector of its characters, "" and (), a
;;; sequence and a table keyed 0 to n - 1, two tables made in different
;;; orders -- so the =hash of a collection is a sum, in no order, of a mix
;;; of each key's =hash and its element's (%entry-hash), below 2^56.  A
;;; string's (08-strings.dyl) is the same sum, made in C.

;;; A table, deque, vector or stretchy vector of the library's own class
;;; is read as the library reads it, not by a program's methods on the
;;; iteration protocol (Bugs02 B10, Bugs09 L4).

(define-method =hash ((c <collection>))
  (if (id? (%object-class c) <table>)
      (for ((state (%table-from c 0) (%table-next c state))
            (h 0 (%logand (binary+ h (%entry-hash (=hash (car (car (cdr state))))
                                                   (=hash (cdr (car (cdr state))))))
                          72057594037927935)))
           ((not state) h))
      (for ((state (%initial-state c) (%next-state c state))
            (h 0 (%logand (binary+ h (%entry-hash (=hash (%current-key c state))
                                                   (=hash (%current-element c state))))
                          72057594037927935)))
           ((not state) h))))

(define-method =hash ((s <sequence>))
  (if (or (%library-vector? s) (id? (%object-class s) <deque>))
      (for ((i 0 (binary+ i 1))
            (h 0 (%logand (binary+ h (%entry-hash i (=hash (%library-element s i %no-default))))
                          72057594037927935)))
           ((not (binary< i (%library-size s))) h))
      (for ((state (%initial-state s) (%next-state s state))
            (i 0 (binary+ i 1))
            (h 0 (%logand (binary+ h (%entry-hash i (=hash (%current-element s state))))
                          72057594037927935)))
           ((not state) h))))

;;; The elements of the collection C in the order its iteration gives
;;; them, as a list.
(define %iterated-elements
  (method (c)
    (for ((state (%initial-state c) (%next-state c state))
          (l '() (cons (%current-element c state) l)))
         ((not state) (%list-reverse l)))))

;;; The collection C as a list, as the library's own as makes one, not by
;;; the generic function, whose methods a program may add (Bugs02 B10):
;;; a list itself, or the elements as C's iteration gives them.  An
;;; unbounded range is as's error, and a list whose tail is not a list
;;; the <type-error> of the tail (design note 16; Bugs08 C21).
(define %list-of
  (method (c)
    (cond ((%instance? c <list>) (%list-size c) c)
          ((%instance? c <sequence>)
           (%check-range-bounded "as" c)
           (%iterated-elements c))
          (else: (%iterated-elements c)))))

;;; The collection C as a simple object vector, as %list-of
(define %vector-of
  (method (c)
    (if (%instance? c <simple-object-vector>)
        c
        (bind ((l (%list-of c))
               (v (%make-vector (%list-length l) #f)))
          (for ((l l (cdr l)) (i 0 (binary+ i 1)))
               ((id? l '()) v)
            (%vector-element-setter v i (car l)))))))

;;; Conversion of collections by as: to a sequence class, the elements in
;;; their natural order.  The result must be of the class (chapter 11): no
;;; <empty-list> holds elements, and no <pair> is empty.

(define-method as ((class <class>) (c <collection>))
  (cond ((%instance? c class) c)
        ((%subclass? class <mutable-sequence>)
         (%check-range-bounded "as" c)
         ;; A list is made as a <list>, so that the error names C: map-as
         ;; refuses an <empty-list> with elements and an empty <pair>.
         ;; The elements as the collection's iteration gives them, as do
         ;; and shallow-copy see them, not as element finds them by key.
         ;; A collection that is not a sequence: its elements' list by its
         ;; pairs, not by a program's methods on the iteration protocol
         ;; (Bugs09 B1).
         (bind ((result (if (%instance? c <sequence>)
                            (%map-as (if (%subclass? class <list>) <list> class) identity (list c))
                            (%from-list (if (%subclass? class <list>) <list> class)
                                        (%iterated-elements c)))))
           (if (%instance? result class)
               result
               (error "as: ~s cannot be converted to ~s" c class))))
        (else: (error "as: ~s cannot be converted to ~s" c class))))
