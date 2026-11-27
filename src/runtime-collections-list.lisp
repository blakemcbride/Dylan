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
;;;; This file contains all the specializations for the list, pair, and
;;;; empty-list types.       (was Thomas's src/runtime-collections-list.scm)

(in-package #:dylan)

(add-method
 dylan/binary=
 (dylan%function->method
  two-lists
  ;; Chapter 9: lists are = when their elements are = (not id?), and a
  ;; dotted list's final cdrs are = too.
  (lambda (list-1 list-2)
    (dylan%check-runtime-stack)
    (loop
      (cond ((and (consp list-1) (consp list-2))
             (when (false? (dylan-call dylan/= (car list-1) (car list-2)))
               (return dylan%false))
             (setf list-1 (cdr list-1)
                   list-2 (cdr list-2)))
            ((or (consp list-1) (consp list-2)) (return dylan%false))
            ((and (null list-1) (null list-2)) (return t))
            ((or (null list-1) (null list-2)) (return dylan%false))
            (t (return (dylan-call dylan/= list-1 list-2))))))))

(add-method
 dylan/as
 (dylan%function->method
  (make-param-list `((class ,(dylan%make-singleton <list>))
                     (collection ,<collection>)) nil nil nil)
  (lambda (class collection)
    (declare (ignore class))
    ;; Chapter 11: a list is itself, though it be circular
    (cond ((true? (dylan-call dylan/instance? collection <list>)) collection)
          (t (check-as-bounded collection)
             (iterate->list #'identity collection))))))

(add-method
 dylan/as
 (dylan%function->method
  (make-param-list `((class ,(dylan%make-singleton <pair>))
                     (collection ,<collection>)) nil nil nil)
  (lambda (class collection)
    (cond ((true? (dylan-call dylan/instance? collection <pair>)) collection)
          ((progn (check-as-bounded collection) nil))
          ;; Chapter 11: the result is of the class, and no <pair> is empty.
          ((not (initial-state collection))
           (dylan-call dylan/error "as: ~s cannot be converted to ~s"
                       collection class))
          (t (iterate->list #'identity collection))))))

;;;
;;; LIST SPECIALIZED MAKE
;;; supports size: and fill:
;;;
(add-method
 dylan/make
 (dylan%dylan-callable->method
  (make-param-list `((list ,(dylan%make-singleton <list>)))
                   nil nil '(:size :fill))
  (lambda (multiple-values next-method class &rest rest)
    (declare (ignore multiple-values class))
    (dylan%keyword-validate next-method rest '(:size :fill))
    (let ((size (dylan%find-keyword rest :size (lambda () 0)))
          (fill (dylan%find-keyword rest :fill (lambda () dylan%false))))
      (when (or (not (integerp size)) (minusp size))
        (dylan-call dylan/error "make: size: must be a non-negative integer: ~s" size))
      (check-room size 16)
      (make-list size :initial-element fill)))))

;;;
;;; <pair> is not instantiable (chapter 12 lists <list> among the
;;; instantiable collection classes, not <pair>): pairs are made by cons.
;;;
(add-method
 dylan/make
 (dylan%function->method
  (make-param-list `((pair ,(dylan%make-singleton <pair>))) nil nil :any)
  (lambda (class &rest rest)
    (declare (ignore rest))
    (dylan-call dylan/error "cannot make an instance of this class: ~s" class))))

;;;
;;; EMPTY-LIST SPECIALIZED MAKE
;;;
(add-method
 dylan/make
 (dylan%dylan-callable->method
  (make-param-list `((empty-list ,(dylan%make-singleton <empty-list>)))
                   nil nil '(:size :fill))
  (lambda (multiple-values next-method class &rest rest)
    (declare (ignore multiple-values class))
    (dylan%keyword-validate next-method rest '(:size :fill))
    '())))

;;;
;;; FUNCTIONS FOR COLLECTIONS (page 99)
;;;

;;; A list's copies are lists, of either subclass: <list> is the
;;; instantiable class (chapter 12), as the compiled library has it.
(add-method dylan/class-for-copy
            (one-arg 'list <list> (lambda (list) (declare (ignore list)) <list>)))

(add-method
 dylan/size
 (one-arg 'list <list>
          ;; #f for a circular list.  An improper list has no size;
          ;; design note 16 makes it a <type-error>, of the tail that is
          ;; not a list.
          (lambda (list)
            (let ((length (dylan-list-length list)))
              (cond ((= length -1) dylan%false)
                    ((cdr (cl:last list))
                     (dylan-call dylan/error
                                 (dylan-call dylan/make <type-error>
                                             :value (cdr (cl:last list))
                                             :type <list>)))
                    (t length))))))

(add-method dylan/size
            (one-arg 'pair <empty-list>
                     (lambda (pair) (declare (ignore pair)) 0)))

(add-method
 dylan/member?
 (dylan%dylan-callable->method
  (make-param-list `((value ,<object>) (collection ,<list>))
                   nil nil '(:test))
  (lambda (multiple-values next-method value list &rest keys)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method keys '(:test))
    (let ((test (dylan%find-keyword keys :test (lambda () dylan/id?))))
      (loop for tail = list then (list-rest (cdr tail))
            do (cond ((null tail) (return dylan%false))
                     ((true? (dylan-call test value (car tail))) (return tail))))))))

;;;;
;;;; Functions for Sequences (page 104)
;;;;

(add-method
 dylan/add
 (dylan%function->method one-list-and-an-object
                         (lambda (the-list new-element)
                           (check-range-bounded "add" the-list)
                           ;; Chapter 12: the result shares no structure
                           ;; with the list.
                           (cons new-element (copy-list the-list)))))

(add-method
 dylan/add!
 (dylan%function->method one-list-and-an-object
                         (lambda (list-1 val)
                           ;; Like the book (p. 117)
                           (dylan-call dylan/cons val list-1))))

(add-method
 dylan/concatenate
 (dylan%function->method
  at-least-one-list
  (lambda (list-1 &rest rest)
    (check-bounded "concatenate" (cons list-1 rest))
    ;; A new list: every list is copied, the last too.
    (let ((result '()))
      (dolist (l (cons list-1 (mapcar (lambda (seq) (library-as <list> seq))
                                      rest)))
        (loop for tail = l then (list-rest (cdr tail))
              while tail
              do (push (car tail) result)))
      (nreverse result)))))

(add-method dylan/reverse
            (dylan%function->method
             one-list
             (lambda (list)
               (check-range-bounded "reverse" list)
               (let ((result '()))
                 (loop for tail = list then (list-rest (cdr tail))
                       while tail
                       do (push (car tail) result))
                 result))))

;;; Of a list, a new list, by the library's own remove, not a program's
;;; remove method, as in a compiled program (Bugs02 B10)
(add-method
 dylan/remove!
 (dylan%dylan-callable->method
  (make-param-list `((list ,<list>) (value ,<object>)) nil nil '(:test :count))
  (lambda (multiple-values next-method list value &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:test :count))
    (check-range-bounded "remove!" list)
    (remove-elements list value
                     (dylan%find-keyword rest :test (lambda () dylan/id?))
                     (dylan%find-keyword rest :count (lambda () nil))))))

;; The pairs themselves, relinked, as in a compiled program.
(add-method dylan/reverse!
            (dylan%function->method
             one-list
             (lambda (list)
               (let ((result '()))
                 (loop while list
                       do (let ((next (list-rest (cdr list))))
                            (setf (cdr list) result
                                  result list
                                  list next)))
                 result))))

;;;;
;;;; Operations on LISTS (page 115)
;;;;

(defparameter dylan/cons (dylan%function->method two-objects #'cons))

(defparameter dylan/list (dylan%function->method only-rest-args #'list))

(defparameter dylan/car
  (dylan%function->method one-list
                          (lambda (list) (if (null list) '() (car list)))))

(defparameter dylan/cdr
  (dylan%function->method one-list
                          (lambda (list) (if (null list) '() (cdr list)))))

;;; The c[ad]+r family and their setters are all defined in terms of
;;; DYLAN/CAR and DYLAN/CDR, exactly as in the Scheme.

(macrolet
    ((define-cxr (name &rest operations)
       "OPERATIONS are applied right to left, as in the name."
       `(defparameter ,name
          (dylan%function->method
           one-list
           (lambda (list)
             ,(cl:reduce (lambda (form op)
                           `(dylan-call ,(if (eq op 'a) 'dylan/car 'dylan/cdr)
                                        ,form))
                         (reverse operations)
                         :initial-value 'list)))))
     (define-cxr-setter (name accessor &rest operations)
       `(defparameter ,name
          (dylan%function->method
           one-list-and-an-object
           (lambda (list object)
             (setf (,accessor ,(cl:reduce
                                (lambda (form op)
                                  `(dylan-call ,(if (eq op 'a)
                                                    'dylan/car 'dylan/cdr)
                                               ,form))
                                (reverse operations)
                                :initial-value 'list))
                   object)
             object)))))

  (define-cxr dylan/caar a a)
  (define-cxr dylan/cadr a d)
  (define-cxr dylan/cdar d a)
  (define-cxr dylan/cddr d d)
  (define-cxr dylan/caaar a a a)
  (define-cxr dylan/caadr a a d)
  (define-cxr dylan/cadar a d a)
  (define-cxr dylan/caddr a d d)
  (define-cxr dylan/cdaar d a a)
  (define-cxr dylan/cdadr d a d)
  (define-cxr dylan/cddar d d a)
  (define-cxr dylan/cdddr d d d)

  (define-cxr-setter dylan/setter/car/ car)
  (define-cxr-setter dylan/setter/cdr/ cdr)
  (define-cxr-setter dylan/setter/caar/ car a)
  (define-cxr-setter dylan/setter/cadr/ car d)
  (define-cxr-setter dylan/setter/cdar/ cdr a)
  (define-cxr-setter dylan/setter/cddr/ cdr d)
  (define-cxr-setter dylan/setter/caaar/ car a a)
  (define-cxr-setter dylan/setter/caadr/ car a d)
  (define-cxr-setter dylan/setter/cadar/ car d a)
  (define-cxr-setter dylan/setter/caddr/ car d d)
  (define-cxr-setter dylan/setter/cdaar/ cdr a a)
  (define-cxr-setter dylan/setter/cdadr/ cdr a d)
  (define-cxr-setter dylan/setter/cddar/ cdr d a)
  (define-cxr-setter dylan/setter/cdddr/ cdr d d))

(defparameter dylan/list*
  (dylan%function->method
   only-rest-args
   (lambda (&rest args)
     ;; Each argument but the last, consed in a loop onto the last.
     (let* ((head (list nil)) (end head))
       (loop for (arg . more) on args
             do (if more
                    (setf end (setf (cdr end) (list arg)))
                    (setf (cdr end) arg)))
       (cdr head)))))

(defun dylan-append (&rest lists)
  "Each of LISTS but the last copied, onto the last, which the result shares."
  (let* ((result (list nil)) (end result))
    (loop for (l . more) on lists
          do (if more
                 (loop for tail = (list-rest l) then (list-rest (cdr tail))
                       while tail
                       do (setf end (setf (cdr end) (list (car tail)))))
                 (setf (cdr end) l)))
    (cdr result)))

(defparameter dylan/append
  (dylan%generic-fn 'append at-least-one-list #'dylan-append))

(defparameter dylan/find-pair
  (dylan%generic-fn
   'find-pair
   (make-param-list `((item ,<object>) (list ,<list>)) nil nil '(:test))
   nil))

(add-method
 dylan/find-pair
 (dylan%dylan-callable->method
  (make-param-list `((item ,<object>) (list ,<list>)) nil nil '(:test))
  (lambda (multiple-values next-method item list &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:test))
    (let ((test-fn (dylan%find-keyword rest :test (lambda () dylan/id?))))
      (loop for rest-list = list then (list-rest (cdr rest-list))
            do (cond ((null rest-list) (return dylan%false))
                     ;; N.B. the Scheme tested (car LIST) rather than
                     ;; (car REST-LIST) here; fixed.
                     ;; An empty list is passed over, as by the compiled
                     ;; library and Common Lisp's ASSOC; any other element
                     ;; not a pair is an error.
                     ((null (car rest-list)))
                     ((not (consp (car rest-list)))
                      (return (dylan-call dylan/error "find-pair: ~s is not a list"
                                          (car rest-list))))
                     ((true? (dylan-call test-fn item (caar rest-list)))
                      (find-pair-check-rest (cdr rest-list) rest-list)
                      (return (car rest-list)))))))))

(defun find-pair-check-rest (rest slow)
  "Signal unless each element of the list REST, after find-pair's match at
the pair SLOW, is a list (chapter 12): those of a circular list once each,
until the walk, a step at a time, meets SLOW, moved half as fast."
  (loop with half = nil
        for fast = (list-rest rest) then (list-rest (cdr fast))
        while fast
        do (unless (listp (car fast))
             (dylan-call dylan/error "find-pair: ~s is not a list" (car fast)))
           (when half (setf slow (cdr slow)))
           (setf half (not half))
           (when (eq (cdr fast) slow) (return))))

;;;
;;; Collection Keys
;;;

(add-method
 dylan/element
 (dylan%dylan-callable->method
  (make-param-list `((list ,<list>) (index ,<integer>)) nil nil '(:default))
  (lambda (multiple-values next-method list-1 index &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:default))
    (flet ((none ()
             (dylan%find-keyword
              rest :default
              (lambda ()
                (dylan-call dylan/error
                            "element: there is no element at the index ~s"
                            index)))))
      (if (minusp index)
          (none)
          (loop for tail = list-1 then (list-rest (cdr tail))
                for k downfrom index
                do (cond ((null tail) (return (none)))
                         ((zerop k) (return (car tail))))))))))

;;;
;;; Mutable Collection
;;;

(add-method
 dylan/setter/current-element/
 (dylan%function->method
  (make-param-list `((list ,<list>) (state ,<pair>) (new-value ,<object>))
                   nil nil nil)
  (lambda (list state new-value)
    (declare (ignore list))
    (setf (car state) new-value)
    new-value)))
