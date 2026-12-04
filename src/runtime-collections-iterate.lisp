;;;; -*- Mode: Lisp -*-
;;;;
;;;;              Copyright 1992 Digital Equipment Corporation
;;;;                         All Rights Reserved
;;;;
;;;; Permission to use, copy, and modify this software and its documentation is
;;;; hereby granted only under the following terms and conditions.  Both the
;;;; above copyright notice and this permission notice must appear in all copies
;;;; of the software, derivative works or modified versions, and any portions
;;;; thereof, and both notices must appear in supporting documentation.
;;;;
;;;; Users of this software agree to the terms and conditions set forth herein,
;;;; and hereby grant back to Digital a non-exclusive, unrestricted, royalty-free
;;;; right and license under any changes, enhancements or extensions made to the
;;;; core functions of the software, including but not limited to those affording
;;;; compatibility with other hardware or software environments, but excluding
;;;; applications which incorporate this software.  Users further agree to use
;;;; their best efforts to return to Digital any such changes, enhancements or
;;;; extensions that they make and inform Digital of noteworthy uses of this
;;;; software.  Correspondence should be provided to Digital at:
;;;;
;;;;			Director, Cambridge Research Lab
;;;;			Digital Equipment Corp
;;;;			One Kendall Square, Bldg 700
;;;;			Cambridge MA 02139
;;;;
;;;; This software may be distributed (but not offered for sale or transferred
;;;; for compensation) to third parties, provided such third parties agree to
;;;; abide by the terms and conditions of this notice.
;;;;
;;;; THE SOFTWARE IS PROVIDED "AS IS" AND DIGITAL EQUIPMENT CORP. DISCLAIMS ALL
;;;; WARRANTIES WITH REGARD TO THIS SOFTWARE, INCLUDING ALL IMPLIED WARRANTIES OF
;;;; MERCHANTABILITY AND FITNESS.   IN NO EVENT SHALL DIGITAL EQUIPMENT
;;;; CORPORATION BE LIABLE FOR ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL
;;;; DAMAGES OR ANY DAMAGES WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR
;;;; PROFITS, WHETHER IN AN ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS
;;;; ACTION, ARISING OUT OF OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS
;;;; SOFTWARE.
;;;;
;;;; The Common Lisp translation is Copyright 2026 Blake McBride.  It is a
;;;; derivative work of Thomas and is governed by the notice above; see
;;;; ../LICENSE.
;;;;
;;;; Handles the iteration protocol of collections, including the method
;;;; specializations for all collection types.
;;;;                     (was Thomas's src/runtime-collections-iterate.scm)
;;;;
;;;; THE ITERATION PROTOCOL (page 122)
;;;; The specializations occur immediately after the definition of the
;;;; generic function.
;;;;
;;;; Implementation of iteration state:
;;;;
;;;; <EMPTY-LIST>: no states available
;;;; <PAIR> and <LIST>: the object itself, with NIL terminating
;;;; <ARRAY>: array of index values, incrementing "odometer style"
;;;; <TABLE>: pair of index into hash table and pointer to current entry in
;;;;          bucket.  Pointer is actually the list whose car is the
;;;;          key/element pair.   [state == (list hash-index bucket-left)]
;;;; <BYTE-STRING>: inherits from <array>
;;;; <STRING>: not handled, any user-specified subclass must supply
;;;;           operations
;;;; <DEQUE>: the index of the element
;;;; <RANGE>: current value

(in-package #:dylan)

(declaim (special dylan/next-state dylan/initial-state dylan/current-element
                  dylan/copy-state dylan/final-state dylan/previous-state))

;;; The built-in state methods are written in Lisp, with NIL for "no more
;;; states"; Dylan sees #f.  The runtime's own iteration goes through
;;; INITIAL-STATE, NEXT-STATE and the other functions below, which hand the
;;; Lisp code NIL for #f.  A state may be any other object, the empty list
;;; included (a user's collection may use one), so a state of () is carried
;;; inside the runtime as +EMPTY-LIST-STATE+ and turned back into () when it
;;; goes to a Dylan function.

(defun state-method (param-list lisp-function)
  (dylan%function->method param-list
                          (lambda (&rest arguments)
                            (or-false (apply lisp-function arguments)))))

(defun state-method-1 (name class lisp-function)
  (state-method (make-param-list `((,name ,class)) nil nil nil) lisp-function))

(defvar +empty-list-state+ (make-symbol "EMPTY-LIST-STATE"))

(defun lisp-state (state)
  "The runtime's form of a state from Dylan: NIL for #f."
  (cond ((false? state) nil)
        ((null state) +empty-list-state+)
        (t state)))

(defun dylan-state (state)
  "The Dylan form of a state the runtime holds."
  (if (eq state +empty-list-state+) '() state))

;;; While no method but the predefined ones could apply to a list, a simple
;;; vector or a range (*FAST-ITERATE-LIST*, *FAST-ITERATE-VECTOR* and
;;; *FAST-ITERATE-RANGE*, see runtime-fast-paths.lisp), INITIAL-STATE,
;;; NEXT-STATE and CURRENT-ELEMENT do for one what its predefined methods
;;; do, making the same states: the pair itself for a list, and the index
;;; for a simple vector or a range.  A range is read
;;; afresh each time, as the methods do, since ADD! and REVERSE! change it.

(declaim (ftype function range-size range-ref
                         deque-count deque-ref deque-check))

;;; The library reads a collection of one of its own classes but a list by
;;; its own iteration protocol, not by a program's methods, as the compiled
;;; library does (Bugs02 B10, Bugs09 B1); a list, as there, and a
;;; collection of a program's class, by the generic functions.  The
;;; library's own are copies of the generic functions made when it is
;;; loaded (SNAPSHOT-LIBRARY-COLLECTION-METHODS, below).
(defvar *library-classes*)
(defvar *library-initial-state*)
(defvar *library-next-state*)
(defvar *library-current-element*)
(defvar *library-current-element-setter*)
(defvar *library-current-key*)
(declaim (inline own-protocol))
(defun own-protocol (collection own generic-function)
  "OWN, the library's copy of GENERIC-FUNCTION, for a collection of one of
the library's classes but a list (every collection of one is a direct
instance of a concrete class: a vector, string, stretchy vector, deque,
range, table or array), once the library is loaded; else GENERIC-FUNCTION."
  (if (and own (not (listp collection)) (gethash (get-type collection) *library-classes*))
      own
      generic-function))

;;; Each is the library's own (OWN true) or the program's: the program's
;;; own for-each statement (DYLAN%FOR-EACH) calls the generic functions, as
;;; a compiled program's does.
(declaim (inline protocol-initial-state protocol-next-state protocol-current-element))
(defun protocol-initial-state (collection own)
  (cond ((and (listp collection) *fast-iterate-list*)
         (if (consp collection) collection nil))
        ((and (simple-vector-p collection) *fast-iterate-vector*)
         (if (plusp (length collection)) 0 nil))
        ((and *fast-iterate-range* (instance? collection)
              (eq (instance.class collection) <range>))
         (let ((size (range-size collection)))
           (if (or (null size) (plusp size)) 0 nil)))
        ((and *fast-iterate-deque* (instance? collection)
              (eq (instance.class collection) <deque>))
         (if (plusp (deque-count collection)) 0 nil))
        (t (lisp-state (dylan-call (if own
                                       (own-protocol collection *library-initial-state*
                                                     dylan/initial-state)
                                       dylan/initial-state)
                                   collection)))))
(defun final-state (collection)
  (lisp-state (dylan-call dylan/final-state collection)))
(defun protocol-next-state (collection state own)
  (cond ((and (listp collection) *fast-iterate-list*)
         (and (consp state) (list-rest (cdr state))))
        ((and (simple-vector-p collection) *fast-iterate-vector*
              (typep state 'fixnum))
         (let ((next (1+ state)))
           (if (< next (length collection)) next nil)))
        ((and *fast-iterate-range* (integerp state) (instance? collection)
              (eq (instance.class collection) <range>))
         (let ((size (range-size collection)))
           (if (or (null size) (< (+ state 1) size)) (+ state 1) nil)))
        ((and *fast-iterate-deque* (integerp state) (instance? collection)
              (eq (instance.class collection) <deque>))
         (let ((next (+ state 1)))
           (and (< next (deque-count collection)) next)))
        (t (lisp-state (dylan-call (if own
                                       (own-protocol collection *library-next-state*
                                                     dylan/next-state)
                                       dylan/next-state)
                                   collection (dylan-state state))))))
(defun previous-state (collection state)
  (lisp-state (dylan-call dylan/previous-state collection (dylan-state state))))
(defun copy-state (collection state)
  (lisp-state (dylan-call dylan/copy-state collection (dylan-state state))))
(defun protocol-current-element (collection state own)
  (cond ((and (listp collection) *fast-iterate-list*)
         (car state))
        ((and (simple-vector-p collection) *fast-iterate-vector*
              (typep state 'fixnum)
              (< -1 state (length collection)))
         (svref collection state))
        ((and *fast-iterate-range* (integerp state) (instance? collection)
              (eq (instance.class collection) <range>))
         (range-ref collection state))
        ((and *fast-iterate-deque* (integerp state) (instance? collection)
              (eq (instance.class collection) <deque>))
         (deque-ref collection (deque-check collection state)))
        (t (dylan-call (if own
                           (own-protocol collection *library-current-element*
                                         dylan/current-element)
                           dylan/current-element)
                       collection (dylan-state state)))))
(defun initial-state (collection) (protocol-initial-state collection t))
(defun next-state (collection state) (protocol-next-state collection state t))
(defun current-element (collection state) (protocol-current-element collection state t))
(defun program-initial-state (collection) (protocol-initial-state collection nil))
(defun program-next-state (collection state) (protocol-next-state collection state nil))
(defun program-current-element (collection state)
  (protocol-current-element collection state nil))
(defun current-key (collection state)
  (dylan-call (own-protocol collection *library-current-key* dylan/current-key)
              collection (dylan-state state)))
(defun set-current-element (collection state new-value)
  (dylan-call (own-protocol collection *library-current-element-setter*
                            dylan/setter/current-element/)
              collection (dylan-state state) new-value))

;;; The library's own size and element.  A program may add methods to
;;; size, element and (setter element) for the library's classes, but they
;;; change only its own calls of them (and of first, second and third,
;;; which call element: design note 28).  The library's functions read a
;;; collection of one of its own classes as the library defines it -- by
;;; copies of the three generic functions, made when the library is
;;; loaded (SNAPSHOT-LIBRARY-COLLECTION-METHODS), which the program's
;;; methods do not reach -- and one of the program's classes through the
;;; generic functions themselves.

(defvar *library-classes* nil
  "The classes the library defines, once it is loaded: a hash set.")
(defvar *library-current-element-setter* nil)
(defvar *library-size* nil)
(defvar *library-element* nil)
(defvar *library-element-setter* nil)
(defvar *library-as* nil)
(defvar *library-initial-state* nil)
(defvar *library-next-state* nil)
(defvar *library-current-element* nil)
(defvar *library-current-key* nil)
(defvar *library-member?* nil)
(defvar *library-key-sequence* nil)
(defvar *library-intersection* nil)
(defvar *library-copy-sequence* nil)
(defvar *library-range* nil)
(defvar *library-map-as* nil)
(defvar *library-make* nil)
(defvar *library-add* nil)
(defvar *library-add!* nil)
(defvar *library-remove* nil)
(defvar *library-remove-duplicates* nil)
(defvar *library-sort* nil)

(declaim (inline library-instance-p))
(defun library-instance-p (object)
  (and *library-classes* (gethash (get-type object) *library-classes*)))

(defun library-size (collection)
  (dylan-call (if (library-instance-p collection) *library-size* dylan/size)
              collection))

(defun library-element (collection key &rest default)
  (apply #'dylan-call
         (if (library-instance-p collection) *library-element* dylan/element)
         collection key default))

(defun library-element-setter (collection key new-value)
  (dylan-call (if (library-instance-p collection)
                  *library-element-setter*
                  dylan/setter/element/)
              collection key new-value))

;;; The iteration protocol as the library answers it for its own
;;; classes: the printer reads their elements so (Bugs08 B5).
(defun library-initial-state (collection)
  (dylan-call (if (library-instance-p collection) *library-initial-state* dylan/initial-state)
              collection))

(defun library-next-state (collection state)
  (dylan-call (if (library-instance-p collection) *library-next-state* dylan/next-state)
              collection state))

(defun library-current-element (collection state)
  (dylan-call (if (library-instance-p collection)
                  *library-current-element*
                  dylan/current-element)
              collection state))

(defun library-current-key (collection state)
  (dylan-call (if (library-instance-p collection) *library-current-key* dylan/current-key)
              collection state))

(defun library-less? (a b)
  "Whether A is below B, as the library's own count:, skip: and the like
compare: numbers by the library's own comparison, which a program's
binary< methods do not change (Bugs02 B10), as the compiled library's
inline <; anything else by binary<, which says what is wrong."
  (if (and (realp a) (realp b))
      (< a b)
      (true? (dylan-call dylan/binary< a b))))

(defun library-vector-p (sequence)
  "Whether SEQUENCE is a direct instance of one of the library's vectors,
strings or stretchy vectors, as the compiled library's %library-vector?."
  (let ((class (get-type sequence)))
    (or (eq class <simple-object-vector>) (eq class <byte-string>)
        (eq class <unicode-string>) (eq class <stretchy-vector>))))

(defun own-elements (sequence)
  "The elements of SEQUENCE as a list: one of the library's vectors,
strings or stretchy vectors as the library reads them (Bugs08 B5), any
other by its iteration protocol, as the compiled library's %own-elements
reads them."
  (if (library-vector-p sequence)
      (library-elements sequence)
      (iterate->list #'identity sequence)))

(defun library-elements (collection)
  "The elements of COLLECTION, which has an end, as a list, by the iteration
protocol as the library answers it for its own classes (Bugs08 B6)."
  (loop for state = (library-initial-state collection)
          then (library-next-state collection state)
        while (true? state)
        collect (library-current-element collection state)))

;;; The library's own member?, key-sequence, intersection and
;;; copy-sequence for its own collections, its own range, and its own
;;; map-as and make for its own classes, which it calls, not a program's
;;; methods (Bugs08 B6)
(defun library-member? (value collection &rest keys)
  (apply #'dylan-call
         (if (library-instance-p collection) *library-member?* dylan/member?)
         value collection keys))

(defun library-key-sequence (collection)
  (dylan-call (if (library-instance-p collection) *library-key-sequence* dylan/key-sequence)
              collection))

(defun library-intersection (sequence-1 sequence-2 &rest keys)
  (apply #'dylan-call
         (if (and (library-instance-p sequence-1) (library-instance-p sequence-2))
             *library-intersection*
             dylan/intersection)
         sequence-1 sequence-2 keys))

(defvar *library-class-for-copy* nil)
(defun library-class-for-copy (object)
  "class-for-copy as the library answers it of a collection of one of its
own classes, not by a program's method (Bugs02 B10, Bugs09 B5); of
anything else, class-for-copy itself.  The library's copies ask this."
  (dylan-call (if (and *library-class-for-copy* (library-instance-p object)
                       (subclass? (get-type object) <collection>))
                  *library-class-for-copy*
                  dylan/class-for-copy)
              object))

(defun library-copy-sequence (sequence &rest keys)
  (apply #'dylan-call
         (if (library-instance-p sequence) *library-copy-sequence* dylan/copy-sequence)
         sequence keys))

(defun library-range (&rest keys)
  (apply #'dylan-call (or *library-range* dylan/range) keys))

(defun library-class-p (class)
  (and *library-classes* (gethash class *library-classes*)))

(defun library-map-as (class procedure &rest collections)
  (apply #'dylan-call (if (library-class-p class) *library-map-as* dylan/map-as)
         class procedure collections))

(defun library-make (class &rest keys)
  (apply #'dylan-call (if (library-class-p class) *library-make* dylan/make) class keys))

(defun snapshot-generic-function (generic-function)
  "A generic function with GENERIC-FUNCTION's parameters and methods."
  (let* ((data (generic-function-data generic-function))
         (copy (dylan%create-generic-function (generic-function-data.name data)
                                              (generic-function-data.nrequired data)
                                              (generic-function-data.keys data)
                                              (generic-function-data.rest? data))))
    (setf (generic-function-data.methods (generic-function-data copy))
          (copy-list (generic-function-data.methods data)))
    copy))

(defun snapshot-library-collection-methods ()
  "Run when the library is loaded: record its classes and its methods for
size, element, (setter element) and as."
  (let ((classes (make-hash-table :test 'eq)))
    (loop for (nil variable) in (symbol-value 'dylan%lisp-names-of-predefined-names)
          do (when (and (boundp variable) (class? (symbol-value variable)))
               (setf (gethash (symbol-value variable) classes) t)))
    (setf (gethash <%general-array> classes) t)
    (setf *library-size* (snapshot-generic-function dylan/size)
          *library-element* (snapshot-generic-function dylan/element)
          *library-element-setter* (snapshot-generic-function dylan/setter/element/)
          *library-as* (snapshot-generic-function dylan/as)
          *library-initial-state* (snapshot-generic-function dylan/initial-state)
          *library-next-state* (snapshot-generic-function dylan/next-state)
          *library-current-element* (snapshot-generic-function dylan/current-element)
          *library-current-key* (snapshot-generic-function dylan/current-key)
          *library-current-element-setter*
          (snapshot-generic-function dylan/setter/current-element/)
          *library-member?* (snapshot-generic-function dylan/member?)
          *library-key-sequence* (snapshot-generic-function dylan/key-sequence)
          *library-intersection* (snapshot-generic-function dylan/intersection)
          *library-copy-sequence* (snapshot-generic-function dylan/copy-sequence)
          *library-class-for-copy* (snapshot-generic-function dylan/class-for-copy)
          *library-range* (snapshot-generic-function dylan/range)
          *library-map-as* (snapshot-generic-function dylan/map-as)
          *library-make* (snapshot-generic-function dylan/make)
          *library-add* (snapshot-generic-function dylan/add)
          *library-add!* (snapshot-generic-function dylan/add!)
          *library-remove* (snapshot-generic-function dylan/remove)
          *library-remove-duplicates* (snapshot-generic-function dylan/remove-duplicates)
          *library-sort* (snapshot-generic-function dylan/sort)
          *library-classes* classes)))

;;; add, add!, remove, remove-duplicates and sort as the library answers
;;; them of a sequence of one of its own classes, not by a program's
;;; methods: the library's add-new and its ! functions call these.  Of any
;;; other sequence, the generic function itself (Bugs10 B3).
(defun library-add (sequence new-element)
  (dylan-call (if (library-instance-p sequence) *library-add* dylan/add)
              sequence new-element))

(defun library-add! (sequence new-element)
  (dylan-call (if (library-instance-p sequence) *library-add!* dylan/add!)
              sequence new-element))

(defun library-remove (sequence value &rest keys)
  (apply #'dylan-call (if (library-instance-p sequence) *library-remove* dylan/remove)
         sequence value keys))

(defun library-remove-duplicates (sequence &rest keys)
  (apply #'dylan-call
         (if (library-instance-p sequence) *library-remove-duplicates* dylan/remove-duplicates)
         sequence keys))

(defun library-sort (sequence &rest keys)
  (apply #'dylan-call (if (library-instance-p sequence) *library-sort* dylan/sort)
         sequence keys))

(defun library-as (class collection)
  "COLLECTION as CLASS: by the library's own as, not a program's method,
if CLASS is one of the library's classes (Bugs02 B10)."
  (dylan-call (if (and *library-classes* (gethash class *library-classes*))
                  *library-as*
                  dylan/as)
              class collection))

(defun collection-size (collection)
  "The size of COLLECTION, as the library reads it, or NIL where SIZE
answers #f (an unbounded collection)."
  (false->nil (library-size collection)))

(defun unbounded-range-p (collection)
  (and (true? (library-instance? collection <range>))
       (null (collection-size collection))))

(defun circular-list-p (list)
  "Whether LIST is a list that holds itself; an improper list does not."
  (loop with slow = list and fast = list
        while (and (consp fast) (consp (cdr fast)))
        do (setf slow (cdr slow)
                 fast (cddr fast))
        when (eq slow fast)
          return t))

(defun endless (collection)
  "What has no end about COLLECTION, as an error says it, or NIL."
  (cond ((consp collection)
         (and (circular-list-p collection) "list is circular"))
        ((unbounded-range-p collection) "range is unbounded")))

(defun check-range-bounded (name collection)
  "Signal NAME's error, as a compiled program does, if COLLECTION is an
unbounded range or a circular list, all of whose elements a sequence made
of it would need: it would have no end."
  (let ((endless (endless collection)))
    (when endless
      (dylan-call dylan/error (format nil "~a: the ~a" name endless)))))

(defun check-some-bounded (name collections)
  "Signal NAME's error if each of COLLECTIONS, walked in step, is an
unbounded range or a circular list: the walk would have no end."
  (when (every #'endless collections)
    (dylan-call dylan/error (format nil "~a: the ~a" name (endless (car collections))))))

(defun check-as-bounded (collection)
  "Signal, as a compiled program does, if COLLECTION is an unbounded range
or a circular list: as cannot make another collection of it, which would
have no end."
  (check-range-bounded "as" collection))

;;; Arrays, vectors included: the state is the row-major index of the
;;; element, as in the compiled library.

(declaim (ftype function general-array-p vector-value locate-array-element))

(defun index-out-of-range (index)
  (dylan-call dylan/error "element: the index is out of range: ~s" index))

(defun array-count (array)
  "The number of elements of ARRAY."
  (cond ((simple-vector-p array) (length array))
        ((stringp array) (length array))
        ((general-array-p array)
         (cl:reduce #'* (dylan-call dylan/get-array-dimensions array)))
        (t (length (vector-value array)))))

(defun row-major-indices (dimensions index)
  "The subscripts of the element at the row-major INDEX of an array of
DIMENSIONS, as the compiled library computes them."
  (if (null dimensions)
      '()
      (let ((inner (cl:reduce #'* (cdr dimensions))))
        (multiple-value-bind (q r) (truncate index inner)
          (cons q (row-major-indices (cdr dimensions) r))))))

(defun array-row-major-place (array index)
  "The row vector holding the element of the general ARRAY at the
row-major INDEX, and the index in it."
  (unless (< -1 index (array-count array)) (index-out-of-range index))
  (locate-array-element
   array (row-major-indices (dylan-call dylan/get-array-dimensions array) index)
   (lambda (kind index) (declare (ignore kind)) (index-out-of-range index))))

(defun array-row-major-ref (array index)
  (multiple-value-bind (row i) (array-row-major-place array index)
    (aref row i)))

;;
;; INITIAL-STATE
;;
;;; The library's iteration protocol methods are on the classes the
;;; compiled library's are (runtime/dylan), so that a program's method on
;;; one of the library's classes replaces one of them, or is more or less
;;; specific than one, as it is there (Bugs09 B1).  A collection with no
;;; iteration protocol is no applicable method, as there.
(defparameter dylan/initial-state
  (dylan%generic-fn 'initial-state one-collection nil))

(defparameter +array-classes+
  (list <simple-object-vector> <byte-string> <unicode-string> <stretchy-vector>
        <%general-array>)
  "The library's classes of arrays with storage, whose state is the
row-major index of an element, each with its own state methods, as in the
compiled library.")

(add-method dylan/initial-state
            (state-method-1 'list <list> #'identity))
(dolist (class +array-classes+)
  (add-method dylan/initial-state
              (state-method-1 'array class
                       (lambda (array)
                         (if (plusp (array-count array)) 0 nil)))))
(add-method dylan/initial-state
            (state-method-1 'deque <deque>
                     (lambda (deque)
                       (if (zerop (deque-count deque)) nil 0))))
;;; A range's state is the index of its element, which is FROM + k*BY.
;;; Computing each element from its index, rather than adding BY to the
;;; last, keeps a range with a float step in agreement with its own SIZE,
;;; LAST and ELEMENT.
(add-method dylan/initial-state
            (state-method-1 'range <range>
                     (lambda (range)
                       (let ((size (collection-size range)))
                         (if (or (null size) (plusp size)) 0 nil)))))
(add-method dylan/initial-state
            (state-method-1 'table <table>
                     (lambda (table)
                       (let* ((hash-table (dylan-call dylan/get-hash-table table))
                              (next-bucket (find-next-non-empty-bucket
                                            hash-table -1)))
                         (if next-bucket
                             (list next-bucket (aref hash-table next-bucket))
                             nil)))))

;;
;; FINAL-STATE
;;
(defparameter dylan/final-state (dylan%generic-fn 'final-state one-object nil))

;;; Not specified in the manual; only for efficiency:
;;; (add-method dylan/final-state
;;;             (state-method-1 'string <byte-string>
;;;                      (lambda (string)
;;;                        (let ((length (length string)))
;;;                          (if (zerop length) nil (- length 1))))))
(dolist (class +array-classes+)          ; Not specified in the manual
  (add-method dylan/final-state
              (state-method-1 'array class
                       (lambda (array)
                         (let ((count (array-count array)))
                           (if (plusp count) (- count 1) nil))))))
(add-method dylan/final-state
            (state-method-1 'range <range>
                     (lambda (range)
                       (let ((size (collection-size range)))
                         (cond ((null size)
                                (dylan-call dylan/error
                                            "final-state: the range is unbounded"))
                               ((zerop size) nil)
                               (t (- size 1)))))))
(add-method dylan/final-state
            (state-method-1 'deque <deque>
                     (lambda (deque)
                       (let ((count (deque-count deque)))
                         (if (zerop count) nil (- count 1))))))

;;
;; NEXT-STATE
;;
(defparameter dylan/next-state
  (dylan%generic-fn 'next-state one-collection-and-a-state nil))

;;; Each method takes only the states it makes, so that anything else is
;;; no applicable method, as in the compiled library: a pair for a list
;;; or a table, an integer for a range or a deque, and a simple vector of
;;; indices for an array, a vector included.
(add-method
 dylan/next-state
 (state-method
  (make-param-list `((list ,<list>) (state ,<pair>)) nil nil nil)
  (lambda (list state)
    (declare (ignore list))
    (list-rest (cdr state)))))

(dolist (class +array-classes+)          ; The row-major index
  (add-method
   dylan/next-state
   (state-method
    (make-param-list `((array ,class) (state ,<integer>)) nil nil nil)
    (lambda (array state)
      (let ((next (+ state 1)))
        (if (< next (array-count array)) next nil))))))

(add-method
 dylan/next-state
 (state-method
  (make-param-list `((deque ,<deque>) (state ,<integer>)) nil nil nil)
  (lambda (deque state)
    (let ((next (+ state 1)))
      (and (< next (deque-count deque)) next)))))

(add-method
 dylan/next-state
 (state-method
  (make-param-list `((range ,<range>) (state ,<integer>)) nil nil nil)
  (lambda (range state)
    (let ((size (collection-size range)))
      (if (or (null size) (< (+ state 1) size)) (+ state 1) nil)))))

(add-method
 dylan/next-state
 (state-method
  (make-param-list `((table ,<table>) (state ,<pair>)) nil nil nil)
  (lambda (table state)
    (let ((hash-index (car state))
          (bucket-left (cadr state))
          (hash-table (dylan-call dylan/get-hash-table table)))
      (cond ((null bucket-left)
             (dylan-call dylan/error
                         "(next-state <table> <object>) -- bad state"
                         table state))
            ((null (cdr bucket-left))
             (let ((next-bucket (find-next-non-empty-bucket hash-table
                                                            hash-index)))
               (if next-bucket
                   (list next-bucket (aref hash-table next-bucket))
                   nil)))
            (t (list hash-index (cdr bucket-left))))))))

;;
;; PREVIOUS-STATE
;;
(defparameter dylan/previous-state
  (dylan%generic-fn 'previous-state one-collection-and-a-state nil))

(dolist (class +array-classes+)          ; The row-major index
  (add-method
   dylan/previous-state
   (state-method
    (make-param-list `((array ,class) (state ,<integer>)) nil nil nil)
    (lambda (array state)
      (declare (ignore array))
      (if (zerop state) nil (- state 1))))))

(add-method
 dylan/previous-state
 (state-method
  (make-param-list `((deque ,<deque>) (state ,<integer>)) nil nil nil)
  (lambda (deque state)
    (declare (ignore deque))
    (and (plusp state) (- state 1)))))

(add-method                             ; Not defined in the manual
 dylan/previous-state
 (state-method
  (make-param-list `((range ,<range>) (state ,<integer>)) nil nil nil)
  (lambda (range state)
    (declare (ignore range))
    (if (plusp state) (- state 1) nil))))

;;
;; CURRENT-ELEMENT
;;
(defparameter dylan/current-element
  ;; No method of its own: a collection and state no method takes is no
  ;; applicable method, as in the compiled library
  (dylan%generic-fn 'current-element one-collection-and-a-state nil))

(add-method
 dylan/current-element
 (dylan%function->method
  (make-param-list `((array ,<%general-array>) (state ,<integer>)) nil nil nil)
  (lambda (array state) (array-row-major-ref array state))))
(add-method
 dylan/current-element
 (dylan%function->method
  (make-param-list `((sov ,<simple-object-vector>) (state ,<integer>)) nil nil nil)
  (lambda (vec state)
    (unless (< -1 state (length vec)) (index-out-of-range state))
    (aref vec state))))
;;; A stretchy vector: its index
(add-method
 dylan/current-element
 (dylan%function->method
  (make-param-list `((vector ,<stretchy-vector>) (state ,<integer>)) nil nil nil)
  (lambda (vec state)
    (let ((value (vector-value vec)))
      (unless (< -1 state (length value))
        (dylan-call dylan/error "element: there is no element at the index ~s" state))
      (aref value state)))))
(add-method
 dylan/current-element
 (dylan%function->method
  (make-param-list `((list ,<list>) (state ,<pair>)) nil nil nil)
  (lambda (list state)
    (declare (ignore list))
    (car state))))
(dolist (class (list <byte-string> <unicode-string>))
  (add-method
   dylan/current-element
   (dylan%function->method
    (make-param-list `((string ,class) (state ,<integer>))
                     nil nil nil)
    (lambda (string state)
      (unless (< -1 state (length string)) (index-out-of-range state))
      (char string state)))))
(add-method
 dylan/current-element
 (dylan%function->method
  (make-param-list `((deque ,<deque>) (state ,<integer>)) nil nil nil)
  (lambda (deque state)
    (deque-ref deque (deque-check deque state)))))
(add-method
 dylan/current-element
 (dylan%function->method
  (make-param-list `((range ,<range>) (state ,<integer>)) nil nil nil)
  (lambda (range state)
    ;; FROM + k*BY, the first element too, as element answers.
    (range-ref range state))))
(add-method
 dylan/current-element
 (dylan%function->method
  (make-param-list `((table ,<table>) (state ,<pair>)) nil nil nil)
  (lambda (table state)
    (declare (ignore table))
    (cadr (car (cadr state))))))

(defparameter dylan/copy-state
  (dylan%generic-fn 'copy-state one-collection-and-a-state
                    (lambda (collection state)
                      (declare (ignore collection))
                      state)))

;;; End of Iteration Functions

(defun iterate-until (fn collection)
  "Given FN and a collection, iterate until the collection runs out of
elements or FN returns a non-NIL value."
  (loop with state = (initial-state collection)
        do (if (not state)
               (return nil)
               (let ((result (funcall fn (current-element
                                                     collection state))))
                 (if result
                     (return result)
                     (setf state (next-state
                                             collection state)))))))

(defun iterate->list (fn collection)
  (loop with state = (initial-state collection)
        with value = '()
        do (if state
               (let ((new-value (funcall fn (current-element
                                                        collection state))))
                 (setf state (next-state collection state))
                 (push new-value value))
               (return (nreverse value)))))

;;;; The Iteration Protocol (page 122)
;;;; Actually, these are internal procedures used elsewhere to iterate over
;;;; collections or sets of collections

(declaim (ftype function aligned-keys sequence?))

(defun collections-iterate (fn done? default-value collections &optional program)
  "FN is a Dylan function to be applied to parallel elements from each
collection.  DONE? is a Lisp function applied to the result of FN to test
for loop completion.  It returns NIL to continue the iteration, or a Lisp
thunk to return the value.  DEFAULT-VALUE is returned if any collection
runs out before the DONE? test causes an exit.  PROGRAM: the walk is the
program's own for-each, by the generic functions of the iteration
protocol, not the library's (PROTOCOL-INITIAL-STATE)."
  ;; Chapter 12, "Collection Alignment": unless they are all sequences,
  ;; several collections are aligned by key, and FN sees the elements at
  ;; each key they share.  Among them, what is not a collection has no
  ;; key-sequence, as in the compiled library.
  (when (and (cdr collections) (notevery #'sequence? collections))
    ;; The keys as the library reads them, a list of them by its pairs,
    ;; not by a program's methods on the iteration protocol (Bugs09 B1)
    (let ((keys (library-elements (aligned-keys collections))))
      (when (sequence? (car collections))
        (setf keys (sort keys #'<)))
      (dolist (key keys (return-from collections-iterate default-value))
        (let ((result? (funcall done?
                                (dylan-apply fn
                                             (mapcar (lambda (collection)
                                                       (library-element
                                                        collection key))
                                                     collections)))))
          (when result?
            (return-from collections-iterate (funcall result?)))))))
  (loop with own = (not program)
        with states = (mapcar (lambda (collection)
                                (protocol-initial-state collection own))
                              collections)
        do (if (any? #'not states)
               (return default-value)
               (let* ((ins (mapcar (lambda (collection state)
                                     (protocol-current-element collection state own))
                                   collections states))
                      (next-val (dylan-apply fn ins))
                      (result? (funcall done? next-val)))
                 (if result?
                     (return (funcall result?))
                     (setf states (mapcar (lambda (collection state)
                                            (protocol-next-state collection state own))
                                          collections states)))))))

(defun iterate! (fn collection)
  (loop with state = (initial-state collection)
        while state
        do (funcall fn (current-element collection state))
           (setf state (next-state collection state))))

(defun find-next-non-empty-bucket (hash-table index)
  (loop for i from (+ index 1) below (length hash-table)
        unless (null (aref hash-table i)) return i))

;;
;; DYLAN/GET-STATE: given a collection and a state index, return the
;;                  corresponding state.
;;                  initial-state = 0
;;                  If no corresponding state, return NIL
;;
(defparameter dylan/get-state
  (dylan%generic-fn
   'get-state
   (make-param-list `((collection ,<collection>) (index ,<number>))
                    nil nil nil)
   (lambda (collection index)
     (do ((i 0 (+ i 1))
          (state (initial-state collection)
                 (next-state collection state)))
         ((or (= i index) (not state)) state)))))

;;;;
;;;; Collection Keys (page 123)
;;;;

(defun index-key (key)
  "The index a sequence's KEY denotes, or NIL.  Chapter 12's default
element finds a key with =, so a float = to an integer denotes that
integer, whatever the sequence, as in a compiled program."
  (cond ((integerp key) key)
        ((and (floatp key) (< -1 key 1d15))
         (let ((r (rational key))) (and (integerp r) r)))
        ((extended-float? key) (index-key (extended-float-value key)))
        (t nil)))

(defparameter dylan/element
  (dylan%generic-fn
   'element
   (make-param-list `((collection ,<collection>) (key ,<object>))
                    nil nil '(:default))
   nil))

(add-method
 dylan/element
 (dylan%dylan-callable->method
  (make-param-list `((explicit-key-collection ,<explicit-key-collection>)
                     (key ,<object>))
                   nil nil '(:default))
  (lambda (multiple-values next-method exp-coll key &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:default))
    (let* ((default-marker (cons 1 2))
           ;; N.B. the Scheme looked for the symbol `default' rather than
           ;; the keyword `default:', so the default: argument was in fact
           ;; never found; fixed.
           (default (dylan%find-keyword rest :default
                                        (lambda () default-marker))))
      (do ((state (initial-state exp-coll)
                  (next-state exp-coll state)))
          ((or (not state)
               (true? (dylan-call dylan/=
                                  (current-key exp-coll state)
                                  key)))
           (cond (state (current-element exp-coll state))
                 ((eq default default-marker)
                  (dylan-call dylan/error
                              "element: there is no element for the key ~s"
                              key))
                 (t default))))))))

(defun element-by-protocol (seq key rest)
  "The element of SEQ at the integer KEY, found by the iteration protocol,
or REST's default:."
  (let* ((default-marker (cons 1 2))
         (default (dylan%find-keyword rest :default
                                      (lambda () default-marker))))
    ;; No negative key is among them, nor found in an unbounded range.
    (do ((state (if (minusp key) nil (initial-state seq))
                (next-state seq state))
         (k 0 (+ k 1)))
        ((or (not state) (= k key))
         (cond (state (current-element seq state))
               ((eq default default-marker)
                (dylan-call dylan/error
                            "element: there is no element at the index ~s"
                            key))
               (t default))))))

;;; A sequence's keys are integers: any other key denotes the index
;;; INDEX-KEY finds, if any, and is otherwise absent, so that the answer is
;;; default:, as chapter 12 says.  The library's element methods on
;;; sequences are on the classes the compiled library's are, and take any
;;; key, so that a program's method on a class the library names is
;;; chosen as it is there (Bugs08 B7).
(defun element-method (class integer-function)
  "A method of element on CLASS and any key: an integer key is
INTEGER-FUNCTION's, a method's function; any other is INDEX-KEY's index."
  (dylan%dylan-callable->method
   (make-param-list `((collection ,class) (key ,<object>)) nil nil '(:default))
   (lambda (multiple-values next-method collection key &rest rest)
     (if (integerp key)
         (apply integer-function multiple-values next-method collection key rest)
         (progn
           (dylan%keyword-validate next-method rest '(:default))
           (let ((index (index-key key)))
             (if index
                 (if (or (member :default rest)
                         (not (library-instance-p collection)))
                     (apply #'library-element collection index rest)
                     ;; An index not there is reported as the key given,
                     ;; as the compiled library reports it (Bugs10 B12)
                     (let* ((absent (list nil))
                            (value (library-element collection index :default absent)))
                       (if (eq value absent)
                           (dylan-call dylan/error
                                       "element: there is no element at the index ~s"
                                       key)
                           value)))
                 (dylan%find-keyword
                  rest :default
                  (lambda ()
                    (dylan-call dylan/error
                                "element: there is no element at the index ~s"
                                key))))))))))

(add-method
 dylan/element
 (element-method <sequence>
                 (lambda (multiple-values next-method seq key &rest rest)
                   (declare (ignore multiple-values))
                   (dylan%keyword-validate next-method rest '(:default))
                   (element-by-protocol seq key rest))))

(defparameter dylan/key-sequence
  (dylan%generic-fn 'key-sequence one-collection nil))

(dolist (class (list <explicit-key-collection> <table>))
  (add-method
   dylan/key-sequence
   (dylan%function->method
    (make-param-list `((explicit-key-collection ,class)) nil nil nil)
    (lambda (exp-coll)
      (do ((state (initial-state exp-coll)
                  (next-state exp-coll state))
           (keys '() (cons (current-key exp-coll state) keys)))
          ((not state) (reverse keys)))))))

(add-method
 dylan/key-sequence
 (dylan%function->method
  one-sequence
  (lambda (seq)
    (let ((size (collection-size seq)))
      ;; An unbounded sequence's keys are all the non-negative integers.
      (if (not size)
          (library-range :from 0)
          (library-range :from 0 :through (- size 1) :by 1))))))

;; A vector is an array, whose keys are explicit, but its keys are the
;; range of its indices, as for any sequence (and as the compiler to C
;; answers).
(add-method
 dylan/key-sequence
 (dylan%function->method
  one-vector
  (lambda (vector)
    (library-range :from 0 :through (- (collection-size vector) 1) :by 1))))

(defparameter dylan/current-key
  (dylan%generic-fn
   'current-key
   (make-param-list `((collection ,<explicit-key-collection>)
                      (state ,<object>))
                    nil nil nil)
   ;; No method of its own: a collection and state no method takes is no
   ;; applicable method, as in the compiled library
   nil))

(add-method
 dylan/current-key
 (dylan%function->method
  (make-param-list `((table ,<table>) (state ,<pair>)) nil nil nil)
  (lambda (table state)
    (declare (ignore table))
    (car (car (cadr state))))))
