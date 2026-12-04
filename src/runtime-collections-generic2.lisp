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
;;;; This file is a continuation of runtime-collections-generic1, which had
;;;; to be split because of a limitation in the Gambit compiler.
;;;;                      (was Thomas's src/runtime-collections-generic2.scm)

(in-package #:dylan)

;;;;
;;;; FUNCTIONS FOR SEQUENCES (page 104)
;;;;
;;;; Chapter 12: the run-time system provides default implementations of
;;;; all of these, which work on any sequence through its elements and
;;;; answer an instance of the class-for-copy of the (first) sequence.

(defun sequence->list (sequence)
  (iterate->list #'identity sequence))

(defun list->sequence-like (sequence list)
  "LIST, the library's own list, as an instance of SEQUENCE's
class-for-copy: read by its pairs, not by a program's methods on the
iteration protocol, as the compiled library's %from-list reads it (Bugs09
B1)."
  (sequence-of-class (library-class-for-copy sequence) list))

(defparameter dylan/add
  (dylan%generic-fn
   'add one-sequence-and-an-object
   ;; Made of the class-for-copy as the compiled library makes it
   (lambda (sequence new-element)
     ;; Its elements as the compiled library reads them (%own-elements)
     (copy-like sequence (cons new-element (own-elements sequence))))))

(defparameter dylan/add!
  (dylan%generic-fn 'add! one-sequence-and-an-object
                    (lambda (seq obj)
                      (dylan-call dylan/add seq obj)))) ; Defaults to ADD

(defparameter dylan/add-new
  (dylan%generic-fn
   'add-new
   (make-param-list `((sequence ,<sequence>) (object ,<object>))
                    nil nil '(:test))
   nil))

(add-method
 dylan/add-new
 (dylan%dylan-callable->method
  (make-param-list `((sequence ,<sequence>) (object ,<object>))
                   nil nil '(:test))
  (lambda (multiple-values next-method seq object &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:test))
    (let ((test-fn (dylan%find-keyword rest :test (lambda () dylan/id?))))
      (if (iterate-until (lambda (x) (true? (dylan-call test-fn x object))) seq)
          seq
          (dylan-call dylan/add seq object))))))

(defparameter dylan/add-new!
  (dylan%generic-fn
   'add-new!
   (make-param-list `((sequence ,<sequence>) (object ,<object>))
                    nil nil '(:test))
   nil))

(add-method
 dylan/add-new!
 (dylan%dylan-callable->method
  (make-param-list `((sequence ,<sequence>) (object ,<object>))
                   nil nil '(:test))
  (lambda (multiple-values next-method seq object &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:test))
    (let ((test-fn (dylan%find-keyword rest :test (lambda () dylan/id?))))
      (if (iterate-until (lambda (x) (true? (dylan-call test-fn x object))) seq)
          seq
          (dylan-call dylan/add! seq object))))))

(defun copy-like (sequence elements)
  "A new instance of SEQUENCE's class-for-copy holding the list ELEMENTS."
  (sequence-of-class (library-class-for-copy sequence) elements))

(defun sequence-of-class (class elements)
  "A new instance of the sequence CLASS holding the list ELEMENTS, in order:
made with its size and filled through the iteration protocol, as the
compiled library's %from-list does."
  (if (subclass? class <list>)
      (library-as class elements)
      (let ((result (library-make (string-class-for class elements)
                                  :size (length elements))))
        (if (library-instance-p result)
            ;; One of the library's own is filled as the library fills
            ;; it, not by a program's methods on the iteration protocol
            ;; (Bugs08 B6)
            (loop for element in elements
                  for i from 0
                  do (library-element-setter result i element))
            (loop for state = (initial-state result) then (next-state result state)
                  for rest on elements
                  while state
                  do (set-current-element result state (car rest))))
        result)))

(defparameter dylan/remove
  (dylan%generic-fn
   'remove
   (make-param-list `((sequence ,<sequence>) (value ,<object>))
                    nil nil '(:test :count))
   nil))

(add-method
 dylan/remove
 (dylan%dylan-callable->method
  (make-param-list `((sequence ,<sequence>) (value ,<object>))
                   nil nil '(:test :count))
  (lambda (multiple-values next-method seq value &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:test :count))
    (check-range-bounded "remove" seq)
    (remove-elements seq value
                     (dylan%find-keyword rest :test (lambda () dylan/id?))
                     (dylan%find-keyword rest :count (lambda () nil))))))

(defun remove-elements (seq value test? count)
  "SEQ without up to COUNT (#f or NIL: all) elements TEST? finds the same
as VALUE, as remove answers it: the library's own, which its remove!
methods call, not the generic function (Bugs02 B10)."
  (let (;; No count (or #f) removes every match; a count below 1, none.
        (count (false->nil count)))
    (loop with state = (initial-state seq)
          with kept = '()
          with changed = 0
          do (if state
                 (let ((cur-element (current-element seq state)))
                   ;; Compared as the compiled library compares them
                   (if (and (or (null count) (library-less? changed count))
                            (true? (dylan-call test? cur-element value)))
                       (progn
                         (setf state (next-state seq state))
                         (incf changed))
                       (progn
                         (setf state (next-state seq state))
                         (push cur-element kept))))
                 (return (copy-like seq (nreverse kept)))))))

(defun remove-from-list (elements value test? count)
  "The list ELEMENTS without up to COUNT (#f or NIL: all) elements TEST?
finds the same as VALUE, as REMOVE-ELEMENTS removes them."
  (let ((count (false->nil count))
        (changed 0)
        (kept '()))
    ;; An improper list is the error of its tail, as in the compiled
    ;; library
    (loop for tail = elements then (list-rest (cdr tail))
          while tail
          do (let ((element (car tail)))
               (if (and (or (null count) (library-less? changed count))
                        (true? (dylan-call test? element value)))
                   (incf changed)
                   (push element kept))))
    (nreverse kept)))

(defparameter dylan/remove!
  (dylan%generic-fn
   'remove!
   (make-param-list `((sequence ,<sequence>) (value ,<object>))
                    nil nil '(:test :count))
   nil))

(add-method
 dylan/remove!
 (dylan%dylan-callable->method
  (make-param-list `((sequence ,<sequence>) (value ,<object>))
                   nil nil '(:test :count))
  (lambda (multiple-values next-method seq value &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:test :count))
    (check-range-bounded "remove!" seq)
    (let ((test? (dylan%find-keyword rest :test (lambda () dylan/id?)))
          (count (dylan%find-keyword rest :count (lambda () dylan%false))))
      (dylan-call dylan/remove seq value :test test? :count count)))))

(defparameter dylan/choose
  (dylan%generic-fn
   'choose
   (make-param-list `((predicate ,<function>) (sequence ,<sequence>))
                    nil nil nil)
   (lambda (test? seq)
     (check-range-bounded "choose" seq)
     (loop with state = (initial-state seq)
           with kept = '()
           do (if state
                  (let ((cur-element (current-element
                                                 seq state)))
                    (setf state (next-state seq state))
                    (when (true? (dylan-call test? cur-element))
                      (push cur-element kept)))
                  (return (copy-like seq (nreverse kept))))))))

(defparameter dylan/choose-by
  (dylan%generic-fn
   'choose-by
   (make-param-list `((predicate ,<function>) (test-sequence ,<sequence>)
                      (value-sequence ,<sequence>))
                    nil nil nil)
   (lambda (test? test-sequence value-sequence)
     (check-some-bounded "choose-by" (list test-sequence value-sequence))
     (loop with test-state = (initial-state test-sequence)
           with value-state = (initial-state value-sequence)
           with kept = '()
           do (if (and test-state value-state)
                  (let ((test-element (current-element
                                                  test-sequence test-state))
                        (value-element (current-element
                                                   value-sequence value-state)))
                    (setf test-state (next-state
                                                 test-sequence test-state))
                    (setf value-state (next-state
                                                  value-sequence value-state))
                    (when (true? (dylan-call test? test-element))
                      (push value-element kept)))
                  (return (copy-like value-sequence (nreverse kept))))))))

(defparameter dylan/intersection
  ;; Does intersection result in a set whose elements are unique?
  ;; This implementation may result in a multi-set...
  (dylan%generic-fn
   'intersection
   (make-param-list `((sequence-1 ,<sequence>) (sequence-2 ,<sequence>))
                    nil nil '(:test))
   nil))

(add-method
 dylan/intersection
 (dylan%dylan-callable->method
  (make-param-list `((sequence-1 ,<sequence>) (sequence-2 ,<sequence>))
                   nil nil '(:test))
  (lambda (multiple-values next-method seq-1 seq-2 &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:test))
    (check-range-bounded "intersection" seq-1)
    (let ((test? (dylan%find-keyword rest :test (lambda () dylan/id?))))
      ;; The library's own member?, so that a range answers by
      ;; arithmetic, even an unbounded one, and not a program's method
      ;; (Bugs08 B6); SEQ-1's elements as the library reads them.
      (copy-like seq-1
                 (remove-if-not (lambda (a) (true? (library-member? a seq-2 :test test?)))
                                (library-elements seq-1)))))))

(defparameter dylan/union
  (dylan%generic-fn
   'union
   (make-param-list `((sequence-1 ,<sequence>) (sequence-2 ,<sequence>))
                    nil nil '(:test))
   nil))

(add-method
 dylan/union
 (dylan%dylan-callable->method
  (make-param-list `((sequence-1 ,<sequence>) (sequence-2 ,<sequence>))
                   nil nil '(:test))
  (lambda (multiple-values next-method seq-1 seq-2 &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:test))
    ;; Chapter 12: the test is always called with an element of SEQUENCE-1
    ;; first and one of SEQUENCE-2 second.  The result is SEQUENCE-1's
    ;; elements and those of SEQUENCE-2 that match none of them; duplicates
    ;; within one argument may remain (design note 14).
    (check-range-bounded "union" seq-1)
    (check-range-bounded "union" seq-2)
    (let* ((test? (dylan%find-keyword rest :test (lambda () dylan/id?)))
           (elements-1 (iterate->list #'identity seq-1))
           (extra (remove-if (lambda (b)
                               (some (lambda (a)
                                       (true? (dylan-call test? a b)))
                                     elements-1))
                             (iterate->list #'identity seq-2))))
      (list->sequence-like seq-1 (append elements-1 extra))))))

(defun list-remove-duplicates (elements test?)
  "The list ELEMENTS but those TEST? finds the same as one kept before them.
Each element is compared with those already kept, the latest first, the
earlier element first in each call, as chapter 12 requires and as the
compiled library's %list-remove-duplicates compares them."
  (let ((kept '()))
    (dolist (element elements (nreverse kept))
      (unless (some (lambda (k) (true? (dylan-call test? k element))) kept)
        (push element kept)))))

(defparameter dylan/remove-duplicates
  (dylan%generic-fn
   'remove-duplicates
   (make-param-list `((sequence ,<sequence>)) nil nil '(:test))
   nil))

(add-method
 dylan/remove-duplicates
 (dylan%dylan-callable->method
  (make-param-list `((sequence ,<sequence>)) nil nil '(:test))
  (lambda (multiple-values next-method seq &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:test))
    (check-range-bounded "remove-duplicates" seq)
    ;; (The Scheme compared each element with the first elements of the
    ;; input instead.)
    (let ((test? (dylan%find-keyword rest :test (lambda () dylan/id?))))
      (list->sequence-like seq (list-remove-duplicates (sequence->list seq) test?))))))

(defparameter dylan/remove-duplicates!
  (dylan%generic-fn
   'remove-duplicates!
   (make-param-list `((sequence ,<sequence>)) nil nil '(:test))
   nil))

(add-method
 dylan/remove-duplicates!
 (dylan%dylan-callable->method
  (make-param-list `((sequence ,<sequence>)) nil nil '(:test))
  (lambda (multiple-values next-method seq &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:test))
    (check-range-bounded "remove-duplicates!" seq)
    (let ((test? (dylan%find-keyword rest :test (lambda () dylan/id?))))
      (dylan-call dylan/remove-duplicates seq :test test?)))))

(defparameter dylan/copy-sequence
  (dylan%generic-fn
   'copy-sequence
   (make-param-list `((source ,<sequence>)) nil nil '(:start :end))
   nil))

(add-method
 dylan/copy-sequence
 (dylan%dylan-callable->method
  (make-param-list `((source ,<sequence>)) nil nil '(:start :end))
  (lambda (multiple-values next-method source &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:start :end))
    (unless (true? (dylan%find-keyword rest :end (lambda () dylan%false)))
      (check-range-bounded "copy-sequence" source))
    (let* ((start (dylan%find-keyword rest :start (lambda () 0)))
           (end (check-start-end "copy-sequence: bad start: or end: for ~s: ~s ~s"
                                 source start
                                 (dylan%find-keyword rest :end
                                                     (lambda () dylan%false)))))
      (loop with state = (initial-state source)
            with kept = '()
            with index = 0
            do (if (and state (<= index (- end 1)))
                   ;; Only the elements kept are read, as the compiled
                   ;; library reads them (Bugs09 B2)
                   (progn
                     (when (>= index start)
                       (push (current-element source state) kept))
                     (setf state (next-state source state))
                     (incf index))
                   (return (copy-like source (nreverse kept)))))))))

;;; A vector's or a string's own elements, as the compiled library copies
;;; them, not by a program's methods on the iteration protocol (Bugs08 B5)
(dolist (class (list <simple-object-vector> <byte-string> <unicode-string>))
  (add-method
   dylan/copy-sequence
   (dylan%dylan-callable->method
    (make-param-list `((source ,class)) nil nil '(:start :end))
    (lambda (multiple-values next-method source &rest rest)
      (declare (ignore multiple-values))
      (dylan%keyword-validate next-method rest '(:start :end))
      (let* ((start (dylan%find-keyword rest :start (lambda () 0)))
             (end (check-start-end "copy-sequence: bad start: or end: for ~s: ~s ~s"
                                   source start
                                   (dylan%find-keyword rest :end
                                                       (lambda () dylan%false)))))
        ;; By CLASS, so that each method is a closure of its own
        (if (eq class <simple-object-vector>)
            (subseq source start end)
            (string-like source (subseq source start end))))))))

(defun check-bounded (name sequences)
  "Signal an error if one of SEQUENCES is not a sequence, or is an
unbounded range, which has no end to stop at."
  (dolist (s sequences)
    (unless (true? (library-instance? s <sequence>))
      (dylan-call dylan/error "~a: not a sequence: ~s" name s)))
  (dolist (s sequences)
    (check-range-bounded name s)))

(defparameter dylan/concatenate-as
  (dylan%generic-fn
   'concatenate-as
   (make-param-list `((class ,<class>) (sequence ,<sequence>)) nil 'rest nil)
   (lambda (class seq-1 &rest rest)
     (unless (subclass? class <mutable-sequence>)
       (dylan-call dylan/error
                   "concatenate-as: the class is not a mutable sequence: ~s"
                   class))
     (check-bounded "concatenate-as" (cons seq-1 rest))
     ;; A new instance of CLASS, made as map-as makes one: an abstract
     ;; class cannot be made, though the elements' list is an instance
     ;; of it.  A list's elements are its own pairs', as concatenate and
     ;; the compiled library read them (Bugs09 B2).
     (sequence-of-class class (concatenated-elements class (cons seq-1 rest))))))

(defparameter dylan/concatenate
  (dylan%generic-fn
   'concatenate at-least-one-sequence
   (lambda (seq-1 &rest rest)
     (check-bounded "concatenate" (cons seq-1 rest))
     ;; concatenate-as of the class-for-copy, as in the compiled library
     (concatenate-as-class (library-class-for-copy seq-1) (cons seq-1 rest)))))

(declaim (ftype function concatenated-elements))

(defun concatenate-as-class (class sequences)
  "SEQUENCES concatenated as CLASS, the class-for-copy of the first."
  (unless (true? (library-instance? class <class>))
    (dylan-call dylan/error
                "concatenate-as: the class is not a mutable sequence: ~s" class))
  (unless (subclass? class <mutable-sequence>)
    (dylan-call dylan/error
                "concatenate-as: the class is not a mutable sequence: ~s" class))
  (sequence-of-class class (concatenated-elements class sequences)))

(defun concatenated-elements (class sequences)
  "The elements of SEQUENCES in order, as the compiled library's
%concatenate-as reads them: directly if CLASS is <byte-string> and they are
byte strings, or <simple-object-vector> and they are simple vectors or
strings; else a list's itself and any other's by its iteration protocol."
  (flet ((all-of (&rest classes)
           (every (lambda (s) (member (get-type s) classes)) sequences)))
    (if (or (and (eq class <byte-string>) (all-of <byte-string>))
            (and (eq class <simple-object-vector>)
                 (all-of <simple-object-vector> <byte-string> <unicode-string>)))
        (loop for s in sequences append (coerce s 'list))
        (loop for s in sequences
              append (if (listp s)
                         (loop for tail = s then (list-rest (cdr tail))
                               while tail collect (car tail))
                         (sequence->list s))))))

;;; Chapter 12: the elements of INSERT-SEQUENCE overwrite those of the
;;; sequence from START (default 0) on, in place; an error is signaled if
;;; the sequence has not enough elements from START to hold them all.

(defparameter dylan/replace-subsequence!
  (dylan%generic-fn
   'replace-subsequence!
   (make-param-list `((mutable-sequence ,<mutable-sequence>)
                      (insert-sequence ,<sequence>))
                    nil nil '(:start))
   nil))

(add-method
 dylan/replace-subsequence!
 (dylan%dylan-callable->method
  (make-param-list `((mutable-sequence ,<mutable-sequence>)
                     (insert-sequence ,<sequence>))
                   nil nil '(:start))
  (lambda (multiple-values next-method mutable insert &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:start))
    ;; No target holds an unbounded INSERT's elements
    (unless (collection-size insert)
      (dylan-call dylan/error
                  "replace-subsequence!: the sequence is too short"))
    (let* ((inserted (sequence->list insert))
           (start (let ((start (dylan%find-keyword rest :start (lambda () 0))))
                    ;; A float = to an index is that index, as = finds it
                    (or (index-key start) start))))
      (flet ((too-short ()
               (dylan-call dylan/error
                           "replace-subsequence!: the sequence is too short")))
        (when inserted
          (unless (and (integerp start) (<= 0 start))
            (too-short))
          ;; Only the states written are walked, and the one after, as in
          ;; a compiled program: a dotted list's tail lies past them.  The
          ;; error comes before anything is written.
          (let ((state (loop for s = (initial-state mutable) then (next-state mutable s)
                             for i from 0
                             when (or (null s) (= i start)) return s)))
            (loop for s = state then (next-state mutable s)
                  repeat (length inserted)
                  unless s do (too-short))
            (dolist (element inserted)
              (set-current-element mutable state element)
              (setf state (next-state mutable state))))))
      mutable))))

(defparameter dylan/reverse
  (dylan%generic-fn
   'reverse one-sequence
   (lambda (seq-1)
     ;; Its elements as the compiled library reads them (%own-elements)
     (copy-like seq-1 (reverse (own-elements seq-1))))))

;;; Sequences that can reuse storage for reverse! and sort! should
;;; (chapter 12): a mutable sequence gets its elements back in the new
;;; order, and is the result, as in a compiled program.
(defun mutable-sequence-p (sequence)
  (true? (library-instance? sequence <mutable-sequence>)))

(defun replace-elements! (sequence elements)
  (if (and (library-instance-p sequence) (not (listp sequence)))
      ;; One of the library's own but a list is written as the library
      ;; reads it, not by a program's methods on the iteration protocol,
      ;; as the compiled library writes it (Bugs08 B7)
      (loop for element in elements
            for i from 0
            do (library-element-setter sequence i element))
      (loop for state = (initial-state sequence) then (next-state sequence state)
            while (and state elements)
            do (set-current-element sequence state (pop elements))))
  sequence)

;;; reverse! and sort! have methods on <sequence> and <mutable-sequence>,
;;; as in the compiled library (Bugs08 B7)
(defparameter dylan/reverse!
  (dylan%generic-fn 'reverse! one-sequence
                    (lambda (seq-1) (dylan-call dylan/reverse seq-1))))

;;; A deque's elements too as the library reads them (Bugs08 B5)
(add-method
 dylan/reverse!
 (dylan%function->method
  (make-param-list `((sequence ,<mutable-sequence>)) nil nil nil)
  (lambda (seq)
    (replace-elements! seq (reverse (if (eq (get-type seq) <deque>)
                                        (library-elements seq)
                                        (own-elements seq)))))))

;;; The compiled library's stable merge sort: runs of WIDTH merged into
;;; runs twice as long, from one vector to the other, an element of the
;;; first run going first unless the second's is less by TEST, called with
;;; the second's element first -- so that a test calls on the same pairs,
;;; in the same order, in both implementations.

(defun merge-sort-list (list test)
  "The elements of LIST sorted by TEST, a Lisp predicate, in a new list."
  (let* ((n (loop for tail = list then (list-rest (cdr tail)) ; An improper
                  while tail count t))                       ; list's error
         (from (coerce list 'simple-vector))
         (to (make-array n)))
    (loop for width = 1 then (* width 2)
          while (< width n)
          do (loop for low from 0 below n by (* 2 width)
                   do (let* ((middle (min (+ low width) n))
                             (high (min (+ middle width) n))
                             (i low)
                             (j middle))
                        (loop for k from low below high
                              do (if (and (< j high)
                                          (or (>= i middle)
                                              (funcall test (svref from j) (svref from i))))
                                     (progn (setf (svref to k) (svref from j)) (incf j))
                                     (progn (setf (svref to k) (svref from i)) (incf i))))))
             (rotatef from to))
    (coerce from 'list)))

(defparameter dylan/sort
  (dylan%generic-fn
   'sort
   (make-param-list `((sequence ,<sequence>)) nil nil '(:test :stable))
   nil))

(add-method
 dylan/sort
 (dylan%dylan-callable->method
  (make-param-list `((sequence ,<sequence>)) nil nil '(:test :stable))
  (lambda (multiple-values next-method seq &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:test :stable))
    ;; A circular list; an unbounded range is as <list>'s error below,
    ;; as the compiled library's range method gives it
    (when (consp seq)
      (check-range-bounded "sort" seq))
    (let ((test? (dylan%find-keyword rest :test (lambda () dylan/<))))
      (dylan%find-keyword rest :stable (lambda () dylan%false)) ; Ignored
      (list->sequence-like seq
                           (merge-sort-list (library-as <list> seq)
                                            (lambda (x y) (true? (dylan-call test? x y)))))))))

(defparameter dylan/sort!
  (dylan%generic-fn
   'sort!
   (make-param-list `((sequence ,<sequence>)) nil nil '(:test :stable))
   nil))

(add-method
 dylan/sort!
 (dylan%dylan-callable->method
  (make-param-list `((sequence ,<sequence>)) nil nil '(:test :stable))
  (lambda (multiple-values next-method seq &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:test :stable))
    (let* ((test? (dylan%find-keyword rest :test (lambda () dylan/<)))
           (stable (dylan%find-keyword rest :stable (lambda () dylan%false))))
      (dylan-call dylan/sort seq :test test? :stable stable)))))

;;; A mutable sequence is sorted in place, its elements put back in order,
;;; with no copy of it made (which its class may not allow).
(add-method
 dylan/sort!
 (dylan%dylan-callable->method
  (make-param-list `((sequence ,<mutable-sequence>)) nil nil '(:test :stable))
  (lambda (multiple-values next-method seq &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:test :stable))
    (when (consp seq)
      (check-range-bounded "sort!" seq))
    (let ((test? (dylan%find-keyword rest :test (lambda () dylan/<))))
      (dylan%find-keyword rest :stable (lambda () dylan%false)) ; Ignored
      (replace-elements! seq (merge-sort-list (library-as <list> seq)
                                              (lambda (x y)
                                                (true? (dylan-call test? x y)))))))))

;;; First, second, third and last take default: (design note 2): the value
;;; when the sequence has no such element, which is otherwise an error.
;;; First, second and third, and their setters, call element or (setter
;;; element) with the index (design note 28), so their errors are
;;; element's, as in a compiled program.

(defun nth-accessor (name index)
  (let ((param-list (make-param-list `((sequence ,<sequence>))
                                     nil nil '(:default))))
    (let ((generic-function (dylan%generic-fn name param-list nil)))
      (add-method
       generic-function
       (dylan%dylan-callable->method
        param-list
        (lambda (multiple-values next-method sequence &rest rest)
          (declare (ignore multiple-values))
          (dylan%keyword-validate next-method rest '(:default))
          (dylan-apply dylan/element sequence index rest))))
      generic-function)))

(defparameter dylan/first (nth-accessor 'first 0))
(defparameter dylan/second (nth-accessor 'second 1))
(defparameter dylan/third (nth-accessor 'third 2))

(defun nth-setter (name index)
  (dylan%generic-fn
   name one-mutable-sequence-and-an-object
   (lambda (sequence new-value)
     (dylan-call dylan/setter/element/ sequence index new-value)
     new-value)))

(defparameter dylan/setter/first/ (nth-setter 'setter/first/ 0))
(defparameter dylan/setter/second/ (nth-setter 'setter/second/ 1))
(defparameter dylan/setter/third/ (nth-setter 'setter/third/ 2))

(defparameter dylan/last
  (let ((param-list (make-param-list `((sequence ,<sequence>))
                                     nil nil '(:default))))
    (let ((generic-function (dylan%generic-fn 'last param-list nil)))
      (add-method
       generic-function
       (dylan%dylan-callable->method
        param-list
        (lambda (multiple-values next-method sequence &rest rest)
          (declare (ignore multiple-values))
          (dylan%keyword-validate next-method rest '(:default))
          ;; The last element the iteration reaches (as the compiler to C
          ;; finds it)
          (let ((state (initial-state sequence)))
            (cond ((null (collection-size sequence))
                   (dylan-call dylan/error "last: the sequence is unbounded"))
                  ((not state)
                   (dylan%find-keyword
                    rest :default
                    (lambda ()
                      (dylan-call dylan/error "last: the sequence is empty"))))
                  (t (do ((previous state state)
                          (state (next-state sequence state)
                                 (next-state sequence state)))
                         ((not state) (current-element sequence previous)))))))))
      generic-function)))

;;; Design note 12: the methods are on <stretchy-vector> and <deque>.
(defparameter dylan/setter/size/
  (dylan%generic-fn 'setter/size/ one-sequence-and-an-object nil))

(defun check-new-size (n old-size)
  "Signal unless N is a size a sequence of OLD-SIZE elements can be given:
a non-negative integer, and one that fits if it grows."
  (unless (and (integerp n) (not (minusp n)))
    (dylan-call dylan/error
                "(setter size): the size must be a non-negative integer: ~s"
                n))
  (when (> n old-size)
    (check-room n 8)))

;;; Design note 11.
(defparameter dylan/setter/last/
  (dylan%generic-fn
   'setter/last/ one-mutable-sequence-and-an-object
   (lambda (sequence new-value)
     (let ((size (collection-size sequence)))
       (cond ((null size)
              (dylan-call dylan/error "last: the sequence is unbounded"))
             ((zerop size)
              (dylan-call dylan/error "last: the sequence is empty")))
       (library-element-setter sequence (- size 1) new-value)
       new-value))))

(defparameter dylan/subsequence-position
  (dylan%generic-fn
   'subsequence-position
   (make-param-list `((big ,<sequence>) (pattern ,<sequence>))
                    nil nil '(:test :count))
   nil))

(add-method
 dylan/subsequence-position
 (dylan%dylan-callable->method
  (make-param-list `((big ,<sequence>) (pattern ,<sequence>))
                   nil nil '(:test :count))
  ;; As the compiled library searches, calling the test on the same
  ;; pairs: a window of BIG's elements from INDEX on, as many as PATTERN
  ;; has, both read only as far as needed; where fewer of BIG's are left
  ;; than PATTERN has, the search ends without a call.  The test is called
  ;; with BIG's element first.
  (lambda (multiple-values next-method big pattern &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:test :count))
    (let ((test (dylan%find-keyword rest :test (lambda () dylan/id?)))
          (count (dylan%find-keyword rest :count (lambda () 1))))
      ;; The countth place, counting from 1: there is none before the first.
      (unless (integerp count)
        (dylan-call dylan/error "subsequence-position: count: must be an integer: ~s"
                    count))
      (unless (< count 1)
        ;; Both endless: the pattern would be read for ever, and the window
        ;; of the other with it (Bugs09 B6)
        (check-some-bounded "subsequence-position" (list big pattern)))
      (if (< count 1)
          dylan%false
          (let ((p '()) (ptail nil) (m 0) (pstate (initial-state pattern))
                (state (initial-state big)) (window '()) (tail nil) (have 0)
                (index 0) (left count))
            (flet ((longer-p ()
                     ;; Has PATTERN more than HAVE elements?
                     (cond ((< have m) t)
                           (pstate
                            (let ((cell (list (current-element pattern pstate))))
                              (if (null p) (setf p cell) (setf (cdr ptail) cell))
                              (setf ptail cell)
                              (incf m)
                              (setf pstate (next-state pattern pstate))
                              t))
                           (t nil))))
              (loop
                ;; Fill the window
                (loop while (and state (longer-p))
                      do (let ((cell (list (current-element big state))))
                           (if (null window) (setf window cell) (setf (cdr tail) cell))
                           (setf tail cell)
                           (incf have)
                           (setf state (next-state big state))))
                (cond ((longer-p) (return dylan%false))
                      ((loop for pe in p
                             for we in window
                             always (true? (dylan-call test we pe)))
                       (when (= left 1) (return index))
                       (decf left)))
                ;; On to the next index; an empty pattern matches at the
                ;; end too, and no further.
                (cond (window (setf window (cdr window)) (decf have))
                      (state (setf state (next-state big state)))
                      (t (return dylan%false)))
                (incf index)))))))))

;;;;
;;;; MUTABLE COLLECTIONS (p. 127)
;;;;

(defparameter dylan/setter/current-element/
  ;; No method of its own, as in the compiled library: a range, say, is
  ;; not mutable, and no method takes it
  (dylan%generic-fn
   'setter/current-element/
   (make-param-list `((mutable-collection ,<mutable-collection>)
                      (state ,<object>) (new-value ,<object>))
                    nil nil nil)
   nil))

;;; The methods are on the classes the compiled library's are (Bugs09 B1):
;;; a collection no method takes is no applicable method.
(defparameter dylan/setter/element/
  (dylan%generic-fn
   'setter/element/
   (make-param-list `((mutable-collection ,<mutable-collection>)
                      (key ,<object>) (new-val ,<object>))
                    nil nil nil)
   nil))

(defun sequence-element-setter (mut-seq key new-value)
  "Set the element of MUT-SEQ at the index KEY denotes, if any (as for
element), by the iteration protocol."
  (let ((index (index-key key)))
    ;; No negative key is among them, as for element.
    (do ((state (if (and index (not (minusp index))) (initial-state mut-seq) nil)
                (next-state mut-seq state))
         (k 0 (+ k 1)))
        ((or (not state) (= k index))
         (if state
             (progn
               (set-current-element mut-seq state new-value)
               new-value)
             (dylan-call dylan/error
                         "element: there is no element at the index ~s"
                         key))))))

(add-method
 dylan/setter/element/
 (dylan%function->method
  (make-param-list `((mutable-sequence ,<mutable-sequence>)
                     (key ,<object>) (new-value ,<object>))
                   nil nil nil)
  #'sequence-element-setter))

;;; A list's, walking its pairs
(add-method
 dylan/setter/element/
 (dylan%function->method
  (make-param-list `((list ,<list>) (key ,<object>) (new-value ,<object>))
                   nil nil nil)
  (lambda (list key new-value)
    (let ((index (index-key key)))
      (do ((rest (if (and index (not (minusp index))) list '()) (cdr rest))
           (k 0 (+ k 1)))
          ((or (atom rest) (= k index))
           (cond ((consp rest) (setf (car rest) new-value))
                 ((null rest)
                  (dylan-call dylan/error
                              "element: there is no element at the index ~s" key))
                 (t (improper-list-tail rest)))))))))

(add-method
 dylan/setter/element/
 (dylan%function->method
  (make-param-list
   `((mutable-explicit-key-collection ,<mutable-explicit-key-collection>)
     (key ,<object>) (new-value ,<object>))
   nil nil nil)
  (lambda (mut-seq key new-value)
    (do ((state (initial-state mut-seq)
                (next-state mut-seq state)))
        ((or (not state)
             (true? (dylan-call dylan/=
                                (current-key mut-seq state)
                                key)))
         (if state
             (progn
               (set-current-element mut-seq state new-value)
               new-value)
             (dylan-call dylan/error
                         "element: there is no element for the key ~s"
                         key)))))))
