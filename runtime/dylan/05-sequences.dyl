module: dylan

;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;
;;; Functions for sequences (chapter 12).  The default methods make their
;;; results instances of the class-for-copy of the (first) sequence
;;; argument, through a list of the elements.

(define %elements
  (method (s)
    (for ((state (%initial-state s) (%next-state s state))
          (l '() (cons (%current-element s state) l)))
         ((not state) (%list-reverse l)))))

;;; The elements of S as a list, as the library reads them: a vector,
;;; string or stretchy vector of its own by %library-element, not by a
;;; program's methods on the iteration protocol, as the interpreter's
;;; methods for them read them (Bugs08 B5); any other sequence by the
;;; protocol.
(define %library-vector?
  (method (s)
    (bind ((c (%object-class s)))
      (or (id? c <simple-object-vector>) (id? c <byte-string>)
          (id? c <unicode-string>) (id? c <stretchy-vector>)))))

(define %direct-elements
  (method (s)
    (for ((i (binary- (%library-size s) 1) (binary- i 1))
          (l '() (cons (%library-element s i %no-default) l)))
         ((binary< i 0) l))))

(define %own-elements
  (method (s)
    (if (%library-vector? s) (%direct-elements s) (%elements s))))

(define %copy-like
  (method (s elements)
    (%from-list (%library-class-for-copy s) elements)))

;;; The elements of S, a sequence, as a list, as the library reads them:
;;; a vector, deque or bounded range of its own by %library-element, not
;;; by a program's methods on the iteration protocol (Bugs08 B6); any
;;; other as %list-of reads it.  Keys are read so.
(define %sequence-list
  (method (s)
    (bind ((c (%object-class s)))
      (if (or (%library-vector? s) (id? c <deque>) (and (id? c <range>) (%library-size s)))
          (%direct-elements s)
          (%list-of s)))))

;;; Whether S is a direct instance of one of the library's sequence classes
(define %library-sequence?
  (method (s)
    (bind ((k (%object-class s)))
      (or (id? k <pair>) (id? k <empty-list>) (%library-vector? s) (id? k <deque>)
          (id? k <range>) (id? k <%general-array>)))))

;;; Adding

(define-generic-function add (sequence new-element))
(define %sequence-add
  (method (s new-element)
    (%copy-like s (cons new-element (%own-elements s)))))
(define-method add ((s <sequence>) new-element) (%sequence-add s new-element))

(define-generic-function add! (sequence new-element))
(define-method add! ((s <sequence>) new-element) (%own-add s new-element))

;;; add, add!, remove, remove-duplicates and sort as the library answers
;;; them of a sequence of one of its own classes, not by a program's
;;; methods: the library's add-new and its ! functions call these, as the
;;; interpreter's do.  Of any other sequence, the generic function itself
;;; (Bugs10 B3).
(define %own-add
  (method (s new-element)
    (bind ((k (%object-class s)))
      (cond ((or (id? k <pair>) (id? k <empty-list>)) (%list-add s new-element))
            ((id? k <deque>) (%deque-add s new-element))
            ((id? k <stretchy-vector>) (%stretchy-vector-add s new-element))
            ((id? k <range>)
             (unless (%library-size s) (error "add: the range is unbounded"))
             (%sequence-add s new-element))
            ((%library-sequence? s) (%sequence-add s new-element))
            (else: (add s new-element))))))

(define %own-add!
  (method (s new-element)
    (bind ((k (%object-class s)))
      (cond ((or (id? k <pair>) (id? k <empty-list>)) (cons new-element s))
            ((id? k <deque>) (%deque-push s new-element))
            ((id? k <stretchy-vector>) (%stretchy-add! s new-element))
            ((id? k <range>)
             (unless (%library-size s) (error "add!: the range is unbounded"))
             (%own-add s new-element))
            ((%library-sequence? s) (%own-add s new-element))
            (else: (add! s new-element))))))

;;; The test is called with an element of the sequence first.
(define %member-by?
  (method (test s value)
    (%collection-any? (method (e) (test e value)) s)))

(define-generic-function add-new (sequence new-element #key test))
(define-method add-new ((s <sequence>) new-element #key (test id?))
  (if (%member-by? test s new-element) s (%own-add s new-element)))

(define-generic-function add-new! (sequence new-element #key test))
(define-method add-new! ((s <sequence>) new-element #key (test id?))
  (if (%member-by? test s new-element) s (%own-add! s new-element)))

;;; Removing

(define %remove-elements
  (method (elements value test count)
    (bind-methods ((loop (l left result)
                     (cond ((id? l '()) (%list-reverse result))
                           ((not (%pair? l)) (%runtime-type-error l <list>))
                           ((and (or (not left) (binary< 0 left)) (test (car l) value))
                            (loop (cdr l) (and left (binary- left 1)) result))
                           (else: (loop (cdr l) left (cons (car l) result))))))
      (loop elements count '()))))

;;; A function that makes a sequence of all of a sequence's elements, of
;;; an unbounded range or a circular list, would never end: NAME's error
;;; instead, as as and concatenate give.  One that walks several in step
;;; ends when one of them does (%check-some-bounded).

;;; Whether L, a list, holds itself; an improper list does not
(define %list-circular?
  (method (l)
    (bind-methods ((loop (slow fast)
                     (if (and (%pair? fast) (%pair? (cdr fast)))
                         (bind ((slow2 (cdr slow)) (fast2 (cdr (cdr fast))))
                           (if (id? slow2 fast2) #t (loop slow2 fast2)))
                         #f)))
      (loop l l))))

;;; What has no end about S, as an error says it, or #f
(define %endless
  (method (s)
    (cond ((%pair? s) (and (%list-circular? s) "list is circular"))
          ((%instance? s <range>) (and (not (%library-size s)) "range is unbounded"))
          (else: #f))))

(define %check-range-bounded
  (method (name s)
    (bind ((endless (%endless s)))
      (when endless (error "~a: the ~a" name endless)))))

(define %check-some-bounded
  (method (name collections)
    (when (%list-every? %endless collections)
      (error "~a: the ~a" name (%endless (car collections))))))

(define-generic-function remove (sequence value #key test count))
(define %sequence-remove
  (method (s value test count)
    (%check-range-bounded "remove" s)
    (%copy-like s (%remove-elements (%elements s) value test count))))
(define-method remove ((s <sequence>) value #key (test id?) count)
  (%sequence-remove s value test count))

(define-generic-function remove! (sequence value #key test count))
(define-method remove! ((s <sequence>) value #key (test id?) count)
  (%check-range-bounded "remove!" s)
  (if (%library-sequence? s)
      (%sequence-remove s value test count)
      (remove s value test: test count: count)))

(define-generic-function choose (predicate sequence))
(define-method choose ((predicate <function>) (s <sequence>))
  (%check-range-bounded "choose" s)
  (%copy-like s (bind-methods ((loop (l r)
                                 (cond ((id? l '()) (%list-reverse r))
                                       ((predicate (car l)) (loop (cdr l) (cons (car l) r)))
                                       (else: (loop (cdr l) r)))))
                  (loop (%elements s) '()))))

(define-generic-function choose-by (predicate test-sequence value-sequence))
(define-method choose-by ((predicate <function>) (tests <sequence>) (values <sequence>))
  (%check-some-bounded "choose-by" (list tests values))
  (bind ((chosen '()))
    (%each-group (list tests values)
                 (method (tv)
                   (when (predicate (car tv)) (set! chosen (cons (car (cdr tv)) chosen)))))
    (%copy-like values (%list-reverse chosen))))

(define-generic-function intersection (sequence1 sequence2 #key test))
;;; member?, not a walk of S2: a range answers it by arithmetic, and an
;;; unbounded one has no end to walk.
(define-method intersection ((s1 <sequence>) (s2 <sequence>) #key (test id?))
  (%sequence-intersection s1 s2 test))

;;; S1's elements as the library reads them, by the library's own member?
;;; of S2, not a program's methods (Bugs08 B6)
(define %sequence-intersection
  (method (s1 s2 test)
    (%check-range-bounded "intersection" s1)
    (%copy-like s1 (%list-choose (method (e) (%library-member? e s2 test)) (%sequence-list s1)))))

;;; intersection as the library answers it of its own sequences, whose
;;; keys it aligns by it, not by a program's intersection method (Bugs08
;;; B6); of any others, intersection itself.
(define %library-intersection
  (method (a b test)
    (bind-methods ((own? (s) (bind ((c (%object-class s)))
                               (or (id? c <pair>) (id? c <empty-list>) (id? c <range>)
                                   (id? c <deque>) (%library-vector? s)))))
      (cond ((and (id? (%object-class a) <range>) (id? (%object-class b) <range>))
             (%range-intersection a b test))
            ((and (own? a) (own? b)) (%sequence-intersection a b test))
            (else: (intersection a b test: test))))))

(define-generic-function union (sequence1 sequence2 #key test))
(define-method union ((s1 <sequence>) (s2 <sequence>) #key (test id?))
  (%check-range-bounded "union" s1)
  (%check-range-bounded "union" s2)
  (bind ((e1 (%elements s1)))
    (%copy-like s1 (%list-append
                    e1
                    (%list-choose (method (f) (not (%list-any? (method (e) (test e f)) e1)))
                                  (%elements s2))))))

(define-generic-function remove-duplicates (sequence #key test))
(define %sequence-remove-duplicates
  (method (s test)
    (%check-range-bounded "remove-duplicates" s)
    (%copy-like s (%list-remove-duplicates (%elements s) test))))
(define-method remove-duplicates ((s <sequence>) #key (test id?))
  (%sequence-remove-duplicates s test))

;;; The elements of the list L but those TEST finds the same as one
;;; before them, which the library calls, not remove-duplicates (Bugs02
;;; B10)
(define %list-remove-duplicates
  (method (l test)
    (bind-methods ((loop (l r)
                     (cond ((id? l '()) (%list-reverse r))
                           ((%list-any? (method (kept) (test kept (car l))) r)
                            (loop (cdr l) r))
                           (else: (loop (cdr l) (cons (car l) r))))))
      (loop l '()))))

(define-generic-function remove-duplicates! (sequence #key test))
(define-method remove-duplicates! ((s <sequence>) #key (test id?))
  (%check-range-bounded "remove-duplicates!" s)
  (if (%library-sequence? s)
      (%sequence-remove-duplicates s test)
      (remove-duplicates s test: test)))

;;; Copying and joining

(define-generic-function copy-sequence (source #key start end))
(define %sequence-copy
  (method (s start end)
    (unless end (%check-range-bounded "copy-sequence" s))
    (%check-start-end "copy-sequence: bad start: or end: for ~s: ~s ~s" s start end)
    (%copy-like s (for ((state (%initial-state s) (%next-state s state))
                        (index 0 (binary+ index 1))
                        (l '() (if (binary< index start) l (cons (%current-element s state) l))))
                       ((or (not state) (and end (not (binary< index end))))
                        (%list-reverse l))))))
(define-method copy-sequence ((s <sequence>) #key (start 0) end)
  (%sequence-copy s start end))

;;; A copy of a sequence of one of the library's own classes, as the
;;; library's copy-sequence makes it, not by a program's copy-sequence
;;; method (Bugs02 B10, Bugs09 B4); of any other, by copy-sequence.
(define %library-copy
  (method (s)
    (bind ((k (%object-class s)))
      (cond ((%vector-class? k) (%copy-vector s 0 (%vector-size s)))
            ((or (id? k <pair>) (id? k <empty-list>) (id? k <deque>)
                 (id? k <stretchy-vector>))
             (%sequence-copy s 0 #f))
            (else: (copy-sequence s))))))

(define-generic-function concatenate-as (class sequence1 #rest more-sequences))
(define-method concatenate-as ((class <class>) (s <sequence>) #rest more)
  (%concatenate-as class (cons s more)))

;;; concatenate-as, which concatenate calls, not the generic function,
;;; whose methods a program may add (Bugs02 B10)
;;; The elements of S as a list: a list's own pairs, as the library walks
;;; its own lists, not by a program's current-element method (Bugs02 B10),
;;; as the interpreter walks them; any other sequence's by its iteration
;;; protocol.  An improper list is the error of its tail.
(define %sequence-elements
  (method (s)
    (if (%instance? s <list>)
        (begin (%list-size s) s)
        (%elements s))))

(define %concatenate-as
  (method (class sequences)
    ;; Chapter 12: CLASS must be a subclass of <mutable-sequence>
    (unless (%subclass? class <mutable-sequence>)
      (error "concatenate-as: the class is not a mutable sequence: ~s" class))
    (%check-bounded "concatenate-as" sequences)
    (bind-methods ((gather (sequences r)
                     (if (id? sequences '())
                         (%list-reverse r)
                         (gather (cdr sequences)
                                 (%list-reduce (method (r e) (cons e r)) r (%sequence-elements (car sequences)))))))
      (if (%vectors-for? class sequences)
          (%concatenate-vectors class sequences)
          (%from-list class (gather sequences '()))))))

;;; Byte strings into a byte string, or vectors and strings into a simple
;;; object vector, are copied directly.
(define %vectors-for?
  (method (class sequences)
    (cond ((id? class <byte-string>)
           (%list-every? (method (s) (%instance? s <byte-string>)) sequences))
          ((id? class <simple-object-vector>)
           (%list-every? (method (s) (or (%instance? s <simple-object-vector>)
                                         (%instance? s <byte-string>)
                                         (%instance? s <unicode-string>)))
                         sequences))
          (else: #f))))

(define %concatenate-vectors
  (method (class sequences)
    (bind ((n (for ((l sequences (cdr l))
                    (n 0 (binary+ n (%vector-size (car l)))))
                   ((id? l '()) n)))
           (result (if (id? class <byte-string>)
                       (%make-byte-string n #\space)
                       (%make-vector n #f))))
      (for ((l sequences (cdr l))
            (i 0 (binary+ i (%vector-size (car l)))))
           ((id? l '()) result)
        (%replace-vector! result i (car l) 0 (%vector-size (car l)))))))

;;; What NAME concatenates are sequences, and an unbounded range has no
;;; end to stop at.  SEQUENCES, the library's own list, is walked as the
;;; library walks lists, not by every?, which a program's method may
;;; replace (Bugs02 B10).
(define %check-bounded
  (method (name sequences)
    (for ((l sequences (cdr l)))
         ((id? l '()))
      (unless (%instance? (car l) <sequence>)
        (error "~a: not a sequence: ~s" name (car l))))
    (for ((l sequences (cdr l)))
         ((id? l '()))
      (%check-range-bounded name (car l)))))

(define-generic-function concatenate (sequence1 #rest sequences))
(define-method concatenate ((s <sequence>) #rest more)
  (%check-bounded "concatenate" (cons s more))
  (%concatenate-as (%library-class-for-copy s) (cons s more)))

;;; Byte strings, most often, at once
(define-method concatenate ((s <byte-string>) #rest more)
  (%check-bounded "concatenate" more)
  (bind ((class (%library-class-for-copy s)))
    (or (and (id? class <byte-string>) (%concatenate-byte-strings s more))
        (%concatenate-as class (cons s more)))))

(define-generic-function replace-subsequence! (mutable-sequence insert-sequence #key start))
;;; The error for too short a target is signalled before anything is
;;; written; INSERT's elements are taken first, as it may be TARGET.  No
;;; target holds an unbounded INSERT's.
(define-method replace-subsequence! ((target <mutable-sequence>) (insert <sequence>)
                                     #key (start 0))
  (unless (%library-size insert)
    (error "replace-subsequence!: the sequence is too short"))
  (bind ((elements (%elements insert)))
    ;; With nothing to write, TARGET is not walked: START may lie past
    ;; its end, or on a dotted list's tail (Bugs11 B3).
    (if (id? elements '())
        target
        (bind ((state (for ((state (%initial-state target) (%next-state target state))
                            (index 0 (binary+ index 1)))
                           ((or (not state) (= index start)) state))))
          (for ((s state (%next-state target s))
                (l elements (cdr l)))
               ((id? l '()))
            (unless s
              (error "replace-subsequence!: the sequence is too short")))
          (for ((s state (%next-state target s))
                (l elements (cdr l)))
               ((id? l '()) target)
            (%current-element-setter target s (car l)))))))

;;; Reversing and sorting

(define-generic-function reverse (sequence))
(define-method reverse ((s <sequence>)) (%copy-like s (%list-reverse (%own-elements s))))

(define-generic-function reverse! (sequence))
(define-method reverse! ((s <sequence>)) (reverse s))

;;; Sequences that can reuse storage for reverse! and sort! should
;;; (chapter 12): a mutable sequence gets its elements back in the new
;;; order, and is the result.
(define %replace-elements!
  (method (s l)
    (if (or (%library-vector? s) (id? (%object-class s) <deque>))
        ;; One of the library's own is written as the library reads it,
        ;; not by a program's methods on the iteration protocol, as the
        ;; interpreter writes it (Bugs08 B7)
        (for ((l l (cdr l)) (i 0 (binary+ i 1)))
             ((id? l '()) s)
          (%library-element-setter s i (car l)))
        (for ((state (%initial-state s) (%next-state s state))
              (l l (cdr l)))
             ((or (not state) (id? l '())) s)
          (%current-element-setter s state (car l))))))

;;; A deque's too as the library reads it, as the interpreter's method
;;; reads it (Bugs08 B5)
(define-method reverse! ((s <mutable-sequence>))
  (%replace-elements! s (%list-reverse (if (id? (%object-class s) <deque>)
                                           (%direct-elements s)
                                           (%own-elements s)))))

;;; A stable merge sort of V, a fresh simple object vector: runs of
;;; WIDTH merged into runs twice as long, from one vector to the other, an
;;; element of the first run going first when neither is less.  Answers
;;; the vector sorted.
(define %sort-vector
  (method (v test)
    (bind ((n (%vector-size v)) (from v) (to (%make-vector n #f)) (less? (id? test binary<)))
      (for ((width 1 (binary* width 2)))
           ((not (binary< width n)) from)
        (for ((low 0 (binary+ low (binary* 2 width))))
             ((not (binary< low n)))
          (bind ((middle (if (binary< (binary+ low width) n) (binary+ low width) n))
                 (high (if (binary< (binary+ middle width) n) (binary+ middle width) n))
                 (i low)
                 (j middle))
            (for ((k low (binary+ k 1)))
                 ((id? k high))
              (if (and (binary< j high)
                       (or (not (binary< i middle))
                           ;; %element< called directly does binary< inline on numbers
                           (if less?
                               (%element< (%vector-element from j) (%vector-element from i))
                               (test (%vector-element from j) (%vector-element from i)))))
                  (begin (%vector-element-setter to k (%vector-element from j))
                         (set! j (binary+ j 1)))
                  (begin (%vector-element-setter to k (%vector-element from i))
                         (set! i (binary+ i 1)))))))
        (bind ((t from)) (set! from to) (set! to t))))))

;;; The elements of the sequence S in a fresh simple object vector
(define %elements-vector
  (method (s)
    (bind ((l (%sequence-elements s))
           (v (%make-vector (%list-length l) #f)))
      (for ((l l (cdr l)) (i 0 (binary+ i 1)))
           ((id? l '()) v)
        (%vector-element-setter v i (car l))))))

(define-generic-function sort (sequence #key test stable))
(define %sequence-sort
  (method (s test)
    (%check-range-bounded "sort" s)
    (bind ((v (%sort-vector (%elements-vector s) (if (id? test <) binary< test)))
           (class (%library-class-for-copy s)))
      (if (id? class <simple-object-vector>)
          v
          (%from-list class (for ((i (binary- (%vector-size v) 1) (binary- i 1))
                                  (l '() (cons (%vector-element v i) l)))
                                 ((binary< i 0) l)))))))
(define-method sort ((s <sequence>) #key (test <) stable)
  (%sequence-sort s test))

(define-generic-function sort! (sequence #key test stable))
(define-method sort! ((s <sequence>) #key (test <) stable)
  (cond ((id? (%object-class s) <range>)
         (unless (%library-size s) (error "as: the range is unbounded"))
         (%sequence-sort s test))
        ((%library-sequence? s) (%sequence-sort s test))
        (else: (sort s test: test))))

(define-method sort! ((s <mutable-sequence>) #key (test <) stable)
  (%check-range-bounded "sort!" s)
  (bind ((v (%sort-vector (%elements-vector s) (if (id? test <) binary< test))))
    (%replace-elements! s (for ((i (binary- (%vector-size v) 1) (binary- i 1))
                                (l '() (cons (%vector-element v i) l)))
                               ((binary< i 0) l)))))

;;; Particular elements

;;; first, second and third take default: (design note 2) and call element
;;; with it and the index (design note 28).
(define %nth
  (method (s index default)
    (if (id? default %no-default) (element s index) (element s index default: default))))
(define-generic-function first (sequence #key default))
(define-method first ((s <sequence>) #key (default %no-default)) (%nth s 0 default))
(define-generic-function second (sequence #key default))
(define-method second ((s <sequence>) #key (default %no-default)) (%nth s 1 default))
(define-generic-function third (sequence #key default))
(define-method third ((s <sequence>) #key (default %no-default)) (%nth s 2 default))

(define-generic-function (setter first) (sequence new-value))
(define-method (setter first) ((s <mutable-sequence>) new-value) (set! (element s 0) new-value))
(define-generic-function (setter second) (sequence new-value))
(define-method (setter second) ((s <mutable-sequence>) new-value) (set! (element s 1) new-value))
(define-generic-function (setter third) (sequence new-value))
(define-method (setter third) ((s <mutable-sequence>) new-value) (set! (element s 2) new-value))

;;; last takes default: too (design note 2).
(define-generic-function last (sequence #key default))
(define-method last ((s <sequence>) #key (default %no-default))
  (bind ((state (%initial-state s)))
    (cond ((not (%library-size s)) (error "last: the sequence is unbounded"))
          ((not state)
           (if (id? default %no-default) (error "last: the sequence is empty") default))
          (else:
           (for ((state state (%next-state s state))
                 (previous state state))
                ((not state) (%current-element s previous)))))))

(define-generic-function (setter last) (sequence new-value))
(define-method (setter last) ((s <mutable-sequence>) new-value)
  (bind ((n (%library-size s)))
    (cond ((not n) (error "last: the sequence is unbounded"))
          ((zero? n) (error "last: the sequence is empty"))
          (else: (%library-element-setter s (binary- n 1) new-value)))))

;;; Searching: the index of the COUNTth place PATTERN occurs in BIG.  BIG
;;; is read as the search goes, keeping only the elements a match at INDEX
;;; may need, so that an unbounded sequence is searched too (chapter 12);
;;; PATTERN is read as far as BIG goes, so that it may be unbounded too.

(define-generic-function subsequence-position (big pattern #key test count))
(define-method subsequence-position ((big <sequence>) (pattern <sequence>)
                                     #key (test id?) (count 1))
  ;; The countth place, counting from 1: there is none before the first.
  (unless (%instance? count <integer>)
    (error "subsequence-position: count: must be an integer: ~s" count))
  (bind (;; The elements of PATTERN read so far, M of them, the last in
         ;; the pair PTAIL; PSTATE is #f once they are all read
         (p '())
         (ptail #f)
         (m 0)
         (pstate (%initial-state pattern))
         (state (%initial-state big))
         ;; The elements of BIG read from INDEX on, HAVE of them, the last
         ;; in the pair TAIL
         (window '())
         (tail #f)
         (have 0))
    (bind-methods ((longer? ()
                     ;; Has PATTERN more than HAVE elements?
                     (cond ((binary< have m) #t)
                           (pstate
                            (bind ((cell (list (%current-element pattern pstate))))
                              (if (id? p '()) (set! p cell) (%set-cdr! ptail cell))
                              (set! ptail cell)
                              (set! m (binary+ m 1))
                              (set! pstate (%next-state pattern pstate))
                              #t))
                           (else: #f)))
                   (fill ()
                     (when (and state (longer?))
                       (bind ((cell (list (%current-element big state))))
                         (if (id? window '()) (set! window cell) (%set-cdr! tail cell))
                         (set! tail cell)
                         (set! have (binary+ have 1))
                         (set! state (%next-state big state))
                         (fill))))
                   (matches? (w p)
                     (cond ((id? p '()) #t)
                           ((test (car w) (car p)) (matches? (cdr w) (cdr p)))
                           (else: #f)))
                   (search (index left)
                     (fill)
                     (cond ((longer?) #f)
                           ((matches? window p)
                            (if (= left 1) index (advance index (binary- left 1))))
                           (else: (advance index left))))
                   ;; On to the next index; an empty pattern matches at the
                   ;; end too, and no further.
                   (advance (index left)
                     (cond ((not (id? window '()))
                            (set! window (cdr window))
                            (set! have (binary- have 1))
                            (search (binary+ index 1) left))
                           (state
                            (set! state (%next-state big state))
                            (search (binary+ index 1) left))
                           (else: #f))))
      (cond ((binary< count 1) #f)
            ;; Both endless: the pattern would be read for ever, and the
            ;; window of the other with it (Bugs09 B6)
            (else: (%check-some-bounded "subsequence-position" (list big pattern))
                   (search 0 count))))))

;;; A shallow copy of a sequence is a copy of it, an instance of its
;;; class-for-copy (chapter 11): a range's is a list.
(define-method shallow-copy ((s <sequence>))
  (bind ((class (%library-class-for-copy s)))
    (cond ((instance? s class) (%library-copy s))
          ;; A list by the library's own as, as in the interpreter (Bugs02 B10)
          ((id? class <list>) (%list-of s))
          (else: (as class s)))))

;;; apply's last argument may be any sequence (chapter 8); the runtime
;;; takes lists and simple vectors itself, and asks for the others' elements.
(%set-sequence-hook
  (method (s)
    (if (%instance? s <sequence>)
        (%list-of s)
        (error "apply: the last argument is not a sequence: ~s" s))))
