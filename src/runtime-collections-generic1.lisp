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
;;;; This file contains the implementation of most of the generic functions
;;;; and methods that deal with collections and their subtypes.  The
;;;; organization follows the Dylan manual.  The specializations of methods
;;;; based on collection type are in the file
;;;; runtime-collections-xxx.lisp (where xxx is a collection type).
;;;;                      (was Thomas's src/runtime-collections-generic1.scm)

(in-package #:dylan)

;;;;
;;;; Misc. functions
;;;;

(add-method
 dylan/binary=
 (dylan%function->method
  two-collections
  (lambda (coll-1 coll-2)
    (dylan%check-runtime-stack)
    (let ((key-sequence-1 (library-key-sequence coll-1))
          (size-1 (collection-size coll-1))
          (size-2 (collection-size coll-2)))
      (bool
       (cond ((not (and size-1 size-2)) nil)
             ;; if either one is unbound, then false, since specific methods
             ;; will handle infinite ranges and circular lists
             ((not (= size-1 size-2)) nil)
             (t
              ;; Each key of the first is looked up in the second, with a
              ;; default no element can be, as the compiled library does.
              (loop with absent = (list nil)
                    for key in (library-elements key-sequence-1)
                    for other = (library-element coll-2 key :default absent)
                    unless (and (not (eq other absent))
                                (true? (dylan-call dylan/= (library-element coll-1 key) other)))
                      do (return nil)
                    finally (return t)))))))))

(add-method
 dylan/binary=
 (dylan%function->method
  two-sequences
  ;; Walked in step, as the compiled library walks them: false at the
  ;; first elements that are not = (chapter 9: =, not id?), or when one
  ;; ends before the other.  Neither's size is taken first: a dotted list
  ;; is the error its tail is only if the walk reaches it, and binary= is
  ;; called on the same elements as in a compiled program.  (Of two
  ;; sequences without end whose elements stay =, = does not return, as
  ;; chapter 9 allows.)
  (lambda (seq-1 seq-2)
    (dylan%check-runtime-stack)
    (do ((state-1 (initial-state seq-1) (next-state seq-1 state-1))
         (state-2 (initial-state seq-2) (next-state seq-2 state-2)))
        ((or (not state-1) (not state-2))
         (bool (and (not state-1) (not state-2))))
      (when (false? (dylan-call dylan/=
                                (current-element seq-1 state-1)
                                (current-element seq-2 state-2)))
        (return dylan%false))))))

(add-method
 dylan/shallow-copy
 (dylan%function->method
  (make-param-list `((sequence ,<sequence>)) nil nil nil)
  ;; A copy of the sequence, an instance of its class-for-copy (chapter
  ;; 11): a range's is a list.
  (lambda (seq)
    (let ((class (library-class-for-copy seq)))
      ;; The library's own copy of one of its own sequences, not a
      ;; program's copy-sequence (Bugs02 B10, Bugs09 B4)
      (if (true? (library-instance? seq class))
          (library-copy-sequence seq)
          (library-as class seq))))))

(defvar *as-conversions* (make-hash-table :test 'eq)
  "The library's own way to make an instance of each of its collection
classes from another collection, by the class: a function of the class
and the collection.")

(defun define-as-conversion (class function)
  "Make FUNCTION the library's conversion of a collection to CLASS."
  (setf (gethash class *as-conversions*) function))

(add-method
 dylan/as
 ;; As has one method for collections, as in the compiled library, so that
 ;; a program's method on (singleton <list>) or another class replaces or
 ;; adds to the same method in both (Bugs10 B1); the library's own classes
 ;; are made by their conversions.  Chapter 11: an object already of the
 ;; class is answered unchanged.  A sequence of any other class -- a
 ;; program's own <mutable-sequence> -- is made by make with size:, and
 ;; its elements set in their natural order, as the compiled library does.
 ;; Chapter 12: the default sequence functions answer an instance of the
 ;; class-for-copy, which comes here.
 (dylan%function->method
  (make-param-list `((class ,<class>) (collection ,<collection>)) nil nil nil)
  (lambda (class collection)
    (cond ((gethash class *as-conversions*)
           (funcall (gethash class *as-conversions*) class collection))
          ((true? (library-instance? collection class)) collection)
          ((subclass? class <mutable-sequence>)
           (check-as-bounded collection)
           (let* ((elements (iterate->list #'identity collection))
                  (result (library-make class :size (length elements))))
             (if (and (library-instance-p result) (not (listp result)))
                 ;; One of the library's own but a list is filled as the
                 ;; library fills it, not by a program's methods on the
                 ;; iteration protocol (Bugs08 B6)
                 (loop for i from 0
                       while elements
                       do (library-element-setter result i (pop elements)))
                 (loop with state = (initial-state result)
                       while (and state elements)
                       do (set-current-element result state (pop elements))
                          (setf state (next-state result state))))
             (when elements             ; It made too few places: <empty-list>
               (dylan-call dylan/error "as: ~s cannot be converted to ~s"
                           collection class))
             result))
          (t (dylan-call dylan/error "as: ~s cannot be converted to ~s"
                         collection class))))))

;;;;
;;;; FUNCTIONS FOR COLLECTIONS (page 99)
;;;;

(defparameter dylan/size
  (dylan%generic-fn
   'size one-collection
   (lambda (collection)
     (let ((index 0))
       (iterate-until (lambda (elem)
                        (declare (ignore elem))
                        (incf index)
                        nil)
                      collection)
       index))))

(defparameter dylan/class-for-copy
  (dylan%generic-fn 'class-for-copy one-object
                    (lambda (x) (get-type x))))

(defparameter dylan/empty?
  (dylan%generic-fn
   'empty?
   (make-param-list `((collection ,<collection>)) nil nil nil)
   (lambda (collection)
     (bool (not (initial-state collection))))))

(defparameter dylan/do
  (dylan%generic-fn
   'do
   (make-param-list `((function ,<function>) (collection ,<collection>))
                    nil t nil)
   (lambda (fn &rest collections)
     (collections-iterate fn
                          (lambda (val) (declare (ignore val)) nil)
                          dylan%false
                          collections))))

(defun sequence? (collection)
  (subclass? (get-type collection) <sequence>))

(declaim (ftype function table-has-key-p))  ; runtime-collections-table.lisp

(defun aligned-keys (collections)
  "Chapter 12's collection alignment: the keys common to COLLECTIONS.  A
bounded key sequence goes first, so that the intersection, which walks its
first argument, ends.  A table of the library's own class is asked for
each key, by its hash, which is matching with = as the intersection does,
in time linear in the keys, not quadratic."
  (let ((pairs (stable-sort (mapcar (lambda (collection)
                                      (cons collection
                                            (library-key-sequence collection)))
                                    collections)
                            (lambda (a b)
                              (and (collection-size (cdr a))
                                   (not (collection-size (cdr b))))))))
    (cl:reduce (lambda (keys pair)
                 (if (eq (get-type (car pair)) <table>)
                     (remove-if-not (lambda (key) (table-has-key-p (car pair) key))
                                    (library-elements keys))
                     (library-intersection keys (cdr pair) :test dylan/=)))
               (cdr pairs)
               :initial-value (cdr (car pairs)))))

(defun map-aligned-by-keys (proc first collections
                            &optional (class (library-class-for-copy first)))
  "MAP over collections that are not all sequences: apply PROC to the
elements at each common key, and store the results under those keys in a
new instance of CLASS, by default FIRST's class-for-copy."
  (let ((keys (library-elements (aligned-keys collections))))
    (when (sequence? first)
      (setf keys (sort keys #'<)))
    (flet ((value-at (key)
             (dylan-call dylan/apply proc
                         (mapcar (lambda (c) (library-element c key))
                                 collections))))
      ;; The results' list read by its pairs, as the compiled library's
      ;; %from-list reads it (Bugs09 B1)
      (if (subclass? class <sequence>)
          (sequence-of-class class (mapcar #'value-at keys))
          (let ((result
                  ;; An array is made with the first array's dimensions;
                  ;; anything else, by make alone, as the compiled library
                  ;; makes it.
                  (if (and (subclass? class <array>)
                           (subclass? (get-type first) <array>))
                      (library-make
                                  (if (eq class <%general-array>) <array> class)
                                  :dimensions (dylan-call dylan/dimensions
                                                          first))
                      (library-make class))))
            (dolist (key keys result)
              (library-element-setter result key (value-at key))))))))

(defun map-to-class (class proc li rest)
  "The results of PROC on the elements of LI and the REST of the
collections, in a new instance of CLASS (by default LI's class-for-copy)."
     (let ((all-lists (cons li rest))
           (class (or class (library-class-for-copy li))))
       ;; Chapter 12: CLASS must be a subclass of <mutable-collection>,
       ;; for map's class-for-copy as for map-as's, as the compiled
       ;; library checks it
       (unless (subclass? class <mutable-collection>)
         (dylan-call dylan/error "map-as: the class is not a mutable collection: ~s"
                     class))
       ;; Sequences into a sequence in their natural order; anything else
       ;; by key, into a collection made by make (chapter 12).
       (if (or (not (every #'sequence? all-lists))
               (not (subclass? class <sequence>)))
           (map-aligned-by-keys proc li all-lists class)
           (loop with result = '()
                 with next-states = (mapcar (lambda (li)
                                              (initial-state li))
                                            all-lists)
                 do (if (any? #'not next-states)
                        (return (sequence-of-class class (reverse result)))
                        (let ((next-value
                                (dylan-call dylan/apply
                                            proc
                                            (mapcar (lambda (li st)
                                                      (current-element
                                                       li st))
                                                    all-lists next-states))))
                          (push next-value result)
                          (setf next-states
                                (mapcar (lambda (li st)
                                          (next-state li st))
                                        all-lists next-states))))))))

(defparameter dylan/map
  (dylan%generic-fn
   'map procedure-and-at-least-one-collection
   (lambda (proc li &rest rest)
     (check-some-bounded "map" (cons li rest))
     (map-to-class nil proc li rest))))

(defparameter dylan/map-as
  (dylan%generic-fn
   'map-as
   (make-param-list `((class ,<class>) (proc ,<function>)
                      (collection ,<collection>))
                    nil t nil)
   (lambda (class proc collection &rest rest)
     (check-some-bounded "map-as" (cons collection rest))
     (map-to-class class proc collection rest))))

(defparameter dylan/map-into
  (dylan%generic-fn
   'map-into
   (make-param-list `((mutable-collection ,<mutable-collection>)
                      (procedure ,<function>)
                      (collection ,<collection>))
                    nil t nil)
   ;; Chapter 12: the procedure is applied to corresponding elements of
   ;; the source collections (the collection and more-collections), and
   ;; the results replace the elements of the target.  (The manual's one
   ;; example, (map-into x + '(1 2 3 4)), shows the target's elements
   ;; passed as well; its prose, its signature and design note 27 do not.)
   ;; Sequences are processed in step, stopping when the target or any
   ;; source runs out; otherwise the target and the sources are aligned by
   ;; key (chapter 12, "Collection Alignment").  Tables have a method of
   ;; their own, in which the target takes no part in the alignment.
   (lambda (mut-coll proc coll-1 &rest rest)
     (let ((sources (list* coll-1 rest)))
       (if (and (sequence? mut-coll) (every #'sequence? sources))
           (loop with target-state = (initial-state mut-coll)
                 with states = (mapcar (lambda (c)
                                         (initial-state c))
                                       sources)
                 until (or (not target-state) (some #'not states))
                 do (set-current-element mut-coll
                                target-state
                                (dylan-call dylan/apply proc
                                            (mapcar (lambda (c st)
                                                      (current-element
                                                       c st))
                                                    sources states)))
                    (setf target-state
                          (next-state mut-coll target-state)
                          states
                          (mapcar (lambda (c st)
                                    (next-state c st))
                                  sources states))
                 finally (return mut-coll))
           ;; The keys as the library reads its own list of them, not by a
           ;; program's methods on <pair> (Bugs10 L3)
           (dolist (key (library-elements (aligned-keys (cons mut-coll sources)))
                        mut-coll)
             (library-element-setter mut-coll key
                                     (dylan-call dylan/apply proc
                                                 (mapcar (lambda (c)
                                                           (library-element c key))
                                                         sources)))))))))

(defparameter dylan/any?
  (dylan%generic-fn
   'any?
   (make-param-list `((procedure ,<function>) (collection ,<collection>))
                    nil t nil)
   (lambda (fn &rest collections)
     (collections-iterate fn
                          (lambda (val) (if (true? val) (lambda () val) nil))
                          dylan%false
                          collections))))

(defparameter dylan/every?
  (dylan%generic-fn
   'every?
   (make-param-list `((procedure ,<function>) (collection ,<collection>))
                    nil t nil)
   (lambda (fn &rest collections)
     (collections-iterate fn
                          (lambda (val)
                            (if (true? val) nil (lambda () dylan%false)))
                          t
                          collections))))

(defparameter dylan/reduce
  (dylan%generic-fn
   'reduce
   (make-param-list `((procedure ,<function>) (init-value ,<object>)
                      (collection ,<collection>))
                    nil nil nil)
   (lambda (proc init-value collection)
     ;; Empty if the iteration protocol says so, not a program's empty?
     (if (not (initial-state collection))
         init-value
         (loop with cur-value = init-value
               with state = (initial-state collection)
               do (if state
                      (let ((next-value
                              (dylan-call proc cur-value
                                          (current-element
                                                      collection state))))
                        (setf state (next-state
                                                collection state))
                        (setf cur-value next-value))
                      (return cur-value)))))))

(defparameter dylan/reduce1
  (dylan%generic-fn
   'reduce1
   (make-param-list `((procedure ,<function>) (collection ,<collection>))
                    nil nil nil)
   (lambda (proc collection)
     (if (not (initial-state collection))
         (dylan-call dylan/error "reduce1: the collection is empty")
         (loop with cur-value = (current-element collection
                                            (initial-state
                                                        collection))
               with state = (next-state collection
                                        (initial-state
                                                    collection))
               do (if state
                      (let ((next-value
                              (dylan-call proc cur-value
                                          (current-element
                                                      collection state))))
                        (setf state (next-state
                                                collection state))
                        (setf cur-value next-value))
                      (return cur-value)))))))

(defparameter dylan/member?
  (dylan%generic-fn
   'member?
   (make-param-list `((value ,<object>) (collection ,<collection>))
                    nil nil '(:test))
   nil))

(add-method
 dylan/member?
 (dylan%dylan-callable->method
  (make-param-list `((value ,<object>) (collection ,<collection>))
                   nil nil '(:test))
  (lambda (multiple-values next-method value collection &rest keys)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method keys '(:test))
    (let ((test (dylan%find-keyword keys :test (lambda () dylan/id?))))
      (call-with-escape-continuation
       (lambda (return-value)
         ;; Chapter 12: a true value -- #t, as for every collection but a
         ;; list, whatever true value the test answers
         (iterate! (lambda (obj)
                     (when (true? (dylan-call test value obj))
                       (funcall return-value t)))
                   collection)
         (funcall return-value dylan%false)))))))

(defparameter dylan/find-key
  (dylan%generic-fn
   'find-key
   (make-param-list `((collection ,<collection>) (predicate ,<function>))
                    nil nil '(:skip :failure))
   nil))

(add-method
 dylan/find-key
 (dylan%dylan-callable->method
  (make-param-list `((collection ,<collection>) (predicate ,<function>))
                   nil nil '(:skip :failure))
  (lambda (multiple-values next-method collection predicate &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:skip :failure))
    ;; In the order of iteration, each element once (as the compiler to C
    ;; does it): the index of a sequence's, else the current key.
    (let ((skip (dylan%find-keyword rest :skip (lambda () 0)))
          (failure (dylan%find-keyword rest :failure (lambda () dylan%false)))
          (sequence? (sequence? collection)))
      (do ((state (initial-state collection) (next-state collection state))
           (index 0 (+ index 1)))
          ((not state) failure)
        (when (true? (dylan-call predicate (current-element collection state)))
          ;; A skip below 1 skips none; compared as the compiled library
          ;; compares it
          (if (not (library-less? 0 skip))
              (return (if sequence?
                          index
                          (current-key collection state)))
              (decf skip))))))))

(defparameter dylan/replace-elements!
  (dylan%generic-fn
   'replace-elements!
   (make-param-list `((collection ,<mutable-collection>)
                      (predicate ,<function>)
                      (new-val-fn ,<function>))
                    nil nil '(:count))
   nil))

(add-method
 dylan/replace-elements!
 (dylan%dylan-callable->method
  (make-param-list `((collection ,<mutable-collection>)
                     (predicate ,<function>)
                     (new-val-fn ,<function>))
                   nil nil '(:count))
  (lambda (multiple-values next-method coll predicate new-val-fn &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:count))
    ;; No count (or #f) replaces every match; a count below 1, none.
    (let ((count (false->nil (dylan%find-keyword rest :count (lambda () nil)))))
      (loop with state = (initial-state coll)
            with num-changed = 0
            do (cond ((or (not state)
                          ;; Compared as the compiled library compares it
                          (and count (not (library-less? num-changed count))))
                      (return coll))
                     ((true? (dylan-call predicate
                                         (current-element
                                                     coll state)))
                      (set-current-element
                                  coll state
                                  (dylan-call new-val-fn
                                              (current-element
                                                          coll state)))
                      (setf state (next-state coll state))
                      (incf num-changed))
                     (t (setf state (next-state
                                                coll state)))))))))

;;; START and END must be indexes of the sequence S, END exclusive and not
;;; before START, as in a compiled program; MESSAGE reports them if not.
;;; END is #f when not given.  Answers the end to stop at.
(defun check-start-end (message s start end)
  (let ((n (collection-size s))
        (end (if (false? end) nil end)))
    (when (or (not (integerp start)) (minusp start)
              (and n (> start n))
              (and end (or (not (integerp end)) (< end start)
                           (and n (> end n)))))
      (dylan-call dylan/error message s start (or end dylan%false)))
    (or end n)))

(defparameter dylan/fill!
  (dylan%generic-fn
   'fill!
   (make-param-list `((mutable-collection ,<mutable-collection>)
                      (value ,<object>))
                    nil nil '(:start :end))
   nil))

(add-method
 dylan/fill!
 (dylan%dylan-callable->method
  (make-param-list `((mutable-collection ,<mutable-collection>)
                     (value ,<object>))
                   nil nil '(:start :end))
  (lambda (multiple-values next-method collection new-value &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:start :end))
    ;; Chapter 12: start: and end: are for a mutable sequence only
    (let* ((sequence? (true? (library-instance? collection <sequence>)))
           (start (if sequence? (dylan%find-keyword rest :start (lambda () 0)) 0))
           (end (if sequence?
                    (check-start-end "fill!: bad start: or end: for ~s: ~s ~s"
                                     collection start
                                     (dylan%find-keyword rest :end
                                                         (lambda () dylan%false)))
                    (collection-size collection))))
      (do ((state (initial-state collection)
                  (next-state collection state))
           (index 0 (+ index 1)))
          ((or (not state) (>= index end)) collection)
        (when (and state (>= index start))
          (set-current-element
                      collection state new-value)))))))
