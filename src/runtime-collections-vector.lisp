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
;;;; This file contains all the specializations for the vector,
;;;; simple-object-vector, and stretchy-vector types.
;;;;                        (was Thomas's src/runtime-collections-vector.scm)

(in-package #:dylan)


(add-method
 dylan/as
 (dylan%function->method
  (make-param-list `((class ,(dylan%make-singleton <vector>))
                     (collection ,<collection>)) nil nil nil)
  (lambda (class collection)
    (declare (ignore class))
    (if (true? (library-instance? collection <vector>))
        collection
        (library-as <simple-object-vector> collection)))))

(add-method
 dylan/as
 (dylan%function->method
  (make-param-list `((class ,(dylan%make-singleton <simple-object-vector>))
                     (collection ,<collection>)) nil nil nil)
  (lambda (class collection)
    (declare (ignore class))
    (check-as-bounded collection)
    ;; The elements as the iteration gives them, then a vector of that
    ;; many, as the compiled library's as makes it: a list's iteration
    ;; may be a program's, and its size its pairs' (Bugs09 B1)
    (if (true? (library-instance? collection <simple-object-vector>))
        collection
        (coerce (iterate->list #'identity collection) 'simple-vector)))))

(add-method
 dylan/as
 (dylan%function->method
  (make-param-list `((class ,(dylan%make-singleton <stretchy-vector>))
                     (collection ,<collection>)) nil nil nil)
  (lambda (class collection)
    (declare (ignore class))
    (check-as-bounded collection)
    (if (true? (library-instance? collection <stretchy-vector>))
        collection
        ;; As for <simple-object-vector> above
        (let* ((elements (iterate->list #'identity collection))
               (new-s-vector (library-make <stretchy-vector>
                                         :size (length elements)))
               (vector-value (dylan-call dylan/get-array-value new-s-vector)))
          (loop for element in elements
                for index from 0
                do (setf (aref vector-value index) element))
          new-s-vector)))))

;;;
;;; VECTOR SPECIALIZED MAKE
;;; <vector> ... like the book says, this yields a <simple-object-vector>
;;;
(add-method
 dylan/make
 (dylan%function->method
  (make-param-list `((vector ,(dylan%make-singleton <vector>))) nil nil :any)
  (lambda (class &rest rest)
    (declare (ignore class))
    ;; The library's own make of a simple object vector, not a program's
    ;; method on it, as the compiled library makes one (Bugs09 L5)
    (apply #'library-make <simple-object-vector> rest))))

;;;
;;; SIMPLE-OBJECT-VECTOR SPECIALIZED MAKE
;;; <simple-object-vector> generates a Lisp vector
;;;
(add-method
 dylan/make
 (dylan%dylan-callable->method
  (make-param-list `((sov ,(dylan%make-singleton <simple-object-vector>)))
                   nil nil '(:size :fill))
  (lambda (multiple-values next-method class &rest rest)
    (declare (ignore multiple-values class))
    (dylan%keyword-validate next-method rest '(:size :fill))
    (let ((size (dylan%find-keyword rest :size (lambda () 0)))
          (fill (dylan%find-keyword rest :fill (lambda () dylan%false))))
      (when (or (not (integerp size)) (minusp size))
        (dylan-call
         dylan/error
         "make: size: must be a non-negative integer: ~s" size))
      (check-room size 8)
      (make-array size :initial-element fill)))))

;;;
;;; STRETCHY-VECTOR SPECIALIZED MAKE
;;; <stretchy-vector> has one slot, for the vector itself.  I'm using the
;;; slot that is inherited from <array> for this purpose.  Dimensions here
;;; is a list of one number.
;;;
(add-method
 dylan/make
 (dylan%dylan-callable->method
  (make-param-list `((sv ,(dylan%make-singleton <stretchy-vector>)))
                   nil nil '(:size :fill))
  (lambda (multiple-values next-method class &rest rest)
    (declare (ignore multiple-values class))
    (dylan%keyword-validate next-method rest '(:size :fill))
    (let ((size (dylan%find-keyword rest :size (lambda () 0)))
          (fill (dylan%find-keyword rest :fill (lambda () dylan%false))))
      (when (or (not (integerp size)) (minusp size))
        (dylan-call dylan/error
                    "make: size: must be a non-negative integer: ~s" size))
      (check-room size 8)
      (let ((instance (dylan%make-<object> <stretchy-vector>)))
        (dylan-call dylan/set-array-value! instance
                    (make-array size :initial-element fill))
        (dylan-call dylan/set-array-dimensions! instance (list size))
        instance)))))

;;; A program's subclass is made by make's method on <class>, which calls
;;; initialize: it takes size: and fill: too (chapter 12).
(add-method
 dylan/initialize
 (dylan%dylan-callable->method
  (make-param-list `((sv ,<stretchy-vector>)) nil nil '(:size :fill))
  (lambda (multiple-values next-method sv &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:size :fill))
    (let ((size (dylan%find-keyword rest :size (lambda () 0)))
          (fill (dylan%find-keyword rest :fill (lambda () dylan%false))))
      (when (or (not (integerp size)) (minusp size))
        (dylan-call dylan/error
                    "make: size: must be a non-negative integer: ~s" size))
      (check-room size 8)
      (dylan-call dylan/set-array-value! sv (make-array size :initial-element fill))
      (dylan-call dylan/set-array-dimensions! sv (list size))
      (if (functionp next-method)
          (apply next-method nil nil sv rest)
          sv)))))

;;;
;;; Functions for collections
;;;
;;; On the classes the compiled library's are (Bugs08 B7)
(dolist (class (list <simple-object-vector> <stretchy-vector>))
  (add-method dylan/size (one-arg 'sov class (lambda (vect) (length (vector-value vect))))))

(add-method dylan/empty?
            (one-arg 'sov <simple-object-vector> (lambda (v) (bool (zerop (length v))))))

;;; fill! of a simple vector: its own elements, as the compiled library
;;; fills one
(add-method
 dylan/fill!
 (dylan%dylan-callable->method
  (make-param-list `((vector ,<simple-object-vector>) (value ,<object>))
                   nil nil '(:start :end))
  (lambda (multiple-values next-method vector new-value &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:start :end))
    (let* ((start (dylan%find-keyword rest :start (lambda () 0)))
           (end (check-start-end "fill!: bad start: or end: for ~s: ~s ~s"
                                 vector start
                                 (dylan%find-keyword rest :end (lambda () dylan%false)))))
      (fill vector new-value :start start :end end)
      vector))))

;;;
;;; Functions for sequences
;;;
;;; Any other vector, or one whose method a program's replaces and calls
;;; next-method from, is added to and concatenated as any sequence is, by
;;; the default methods.  (Thomas's methods on <vector> stored into a
;;; simple vector, which signals, and concatenated by calling concatenate
;;; again, which came back to the program's method.)

(add-method
 dylan/add
 (dylan%function->method
  one-stretchy-vector-and-an-object
  ;; At the end, where add! adds, as in a compiled program; of another
  ;; class-for-copy, add! of a copy (chapter 12).
  (lambda (s-vector new-element)
    (if (eq (dylan-call dylan/class-for-copy s-vector) <stretchy-vector>)
        (let ((new-vector (library-make <stretchy-vector>))
              (size (car (dylan-call dylan/get-array-dimensions s-vector))))
          (dylan-call dylan/set-array-value! new-vector
                      (concatenate 'simple-vector
                                   (subseq (dylan-call dylan/get-array-value
                                                       s-vector)
                                           0 size)
                                   (list new-element)))
          (dylan-call dylan/set-array-dimensions! new-vector (list (+ size 1)))
          new-vector)
        ;; The copy holds the elements as the library reads them, as in
        ;; the compiled library
        (dylan-call dylan/add! (copy-like s-vector (own-elements s-vector))
                    new-element)))))

(add-method
 dylan/add!
 (dylan%function->method
  one-stretchy-vector-and-an-object
  ;; The Scheme copied the whole vector to add each element.  Here the
  ;; vector is made adjustable, with a fill pointer, the first time, and
  ;; then grows by doubling; LENGTH and the rest see only the elements.
  (lambda (s-vector new-element)
    (let ((vector (stretchy-value s-vector))
          (size (car (stretchy-dimensions s-vector))))
      (unless (and (adjustable-array-p vector)
                   (array-has-fill-pointer-p vector)
                   (= (fill-pointer vector) size))
        (setf vector (make-array size :adjustable t :fill-pointer size
                                      :initial-contents (subseq vector 0 size)))
        (set-stretchy-value! s-vector vector))
      (vector-push-extend new-element vector (max 8 size))
      (set-stretchy-dimensions! s-vector (list (+ size 1)))
      s-vector))))



(add-method
 dylan/remove!
 (dylan%dylan-callable->method
  (make-param-list `((stretchy-vector ,<stretchy-vector>) (value ,<object>))
                   nil nil '(:test :count))
  (lambda (multiple-values next-method s-vector value &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:test :count))
    ;; Its elements as its iteration gives them, as the compiled library
    ;; reads them (Bugs08 B7)
    (let* ((test? (dylan%find-keyword rest :test (lambda () dylan/id?)))
           (count (dylan%find-keyword rest :count (lambda () nil)))
           (new-vector (coerce (remove-from-list (sequence->list s-vector)
                                                 value test? count)
                               'simple-vector)))
      (dylan-call dylan/set-array-value! s-vector new-vector)
      (dylan-call dylan/set-array-dimensions! s-vector
                  (list (length new-vector)))
      s-vector))))

(add-method
 dylan/remove-duplicates!
 (dylan%dylan-callable->method
  (make-param-list `((stretchy-vector ,<stretchy-vector>)) nil nil '(:test))
  (lambda (multiple-values next-method s-vector &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:test))
    (let ((test? (dylan%find-keyword rest :test (lambda () dylan/id?))))
      (let ((new-vector (dylan-call dylan/remove-duplicates
                                    (dylan-call dylan/get-array-value s-vector)
                                    :test test?)))
        (dylan-call dylan/set-array-value! s-vector new-vector)
        (dylan-call dylan/set-array-dimensions! s-vector
                    (list (length new-vector)))
        s-vector)))))

(add-method
 dylan/reverse
 (dylan%function->method
  one-simple-object-vector
  (lambda (vector-1)
    (let ((result (make-array (length vector-1))))
      (do ((from (- (length vector-1) 1) (- from 1))
           (to 0 (+ to 1)))
          ((< from 0) result)
        (setf (aref result to) (aref vector-1 from)))))))


(defparameter dylan/vector
  (dylan%function->method
   (make-param-list '() nil 'rest-args nil)
   (lambda (&rest args) (coerce args 'simple-vector))))

(add-method
 dylan/current-key
 (dylan%function->method
  (make-param-list `((vector ,<vector>) (state ,<integer>)) nil nil nil)
  (lambda (vector state) (declare (ignore vector)) state)))

;;;
;;; Collection Keys
;;;

(defun vector-element-at (multiple-values next-method vector index &rest rest)
    (declare (ignore multiple-values))
    (dylan%keyword-validate next-method rest '(:default))
    (if (storage-less-array-p vector)
        ;; A program's subclass, with no storage of the library's, by its
        ;; iteration protocol, as for any sequence (chapter 12)
        (element-by-protocol vector index rest)
        (let* ((vector-value (vector-value vector))
               (size (length vector-value)))
          (if (and (>= index 0) (< index size))
              (aref vector-value index)
              ;; N.B. the Scheme looked for the LIST (default:) rather than
              ;; the keyword itself, so the default: value was never found;
              ;; fixed.
              (dylan%find-keyword
               rest :default
               (lambda ()
                 (dylan-call
                  dylan/error
                  "element: there is no element at the index ~s"
                  index)))))))

;;; Any other key: the index it denotes, if any (INDEX-KEY), as for any
;;; sequence.  (Without this, the <explicit-key-collection> method would
;;; take it, since a vector is an <array>.)  On the classes the compiled
;;; library's methods are (Bugs08 B7).
(dolist (class (list <vector> <simple-object-vector> <stretchy-vector>))
  (add-method dylan/element (element-method class #'vector-element-at)))

;;;
;;; Mutable Collections
;;;

(add-method
 dylan/setter/current-element/
 (dylan%function->method
  (make-param-list `((sov ,<simple-object-vector>) (state ,<integer>)
                     (new-value ,<object>))
                   nil nil nil)
  (lambda (sov state new-value)
    (unless (< -1 state (length sov)) (index-out-of-range state))
    (setf (aref sov state) new-value)
    new-value)))

(add-method
 dylan/setter/current-element/
 (dylan%function->method
  (make-param-list `((stretchy-vector ,<stretchy-vector>) (state ,<integer>)
                     (new-value ,<object>))
                   nil nil nil)
  (lambda (st-vector state new-value)
    (let ((value (dylan-call dylan/get-array-value st-vector)))
      (unless (< -1 state (length value))
        (dylan-call dylan/error "element: there is no element at the index ~s" state))
      (setf (aref value state) new-value))
    new-value)))

;;; A simple object vector's and a stretchy vector's own, and any other
;;; vector's by the iteration protocol, on the classes the compiled
;;; library's are (Bugs09 B1)
(dolist (class (list <simple-object-vector> <stretchy-vector>))
  (add-method
   dylan/setter/element/
   (dylan%function->method
    (make-param-list `((vector ,class) (index ,<object>)
                       (new-value ,<object>))
                     nil nil nil)
    ;; Chapter 12: it is an error to set an element whose key is not
    ;; already in the vector.
    (lambda (vector-instance key new-value)
      (let ((vector (vector-value vector-instance))
            (index (index-key key)))
        (unless (and index (< -1 index (length vector)))
          (dylan-call dylan/error
                      "element: there is no element at the index ~s"
                      key))
        (setf (aref vector index) new-value)
        new-value)))))

(add-method
 dylan/setter/element/
 (dylan%function->method
  (make-param-list `((vector ,<vector>) (index ,<object>)
                     (new-value ,<object>))
                   nil nil nil)
  #'sequence-element-setter))

;;; Design note 12: elements past the old size are what MAKE gives without
;;; fill:, #f.
(add-method
 dylan/setter/size/
 (dylan%function->method
  one-stretchy-vector-and-an-object
  ;; In place, as ADD! grows the vector: made adjustable, with a fill
  ;; pointer, the first time; its storage doubles when it must grow.
  (lambda (s-vector n)
    (check-new-size n (car (stretchy-dimensions s-vector)))
    (let ((vector (stretchy-value s-vector))
          (size (car (stretchy-dimensions s-vector))))
      (unless (= n size)
        (unless (and (adjustable-array-p vector)
                     (array-has-fill-pointer-p vector)
                     (= (fill-pointer vector) size))
          (setf vector (make-array size :adjustable t :fill-pointer size
                                        :initial-contents (subseq vector 0 size)))
          (set-stretchy-value! s-vector vector))
        (if (< n size)
            ;; The dropped elements are not kept alive
            (progn (fill vector dylan%false :start n)
                   (setf (fill-pointer vector) n))
            (progn (when (> n (array-dimension vector 0))
                     (setf vector (adjust-array vector
                                                (max n (* 2 (array-dimension vector 0)))))
                     (set-stretchy-value! s-vector vector))
                   (setf (fill-pointer vector) n)
                   (fill vector dylan%false :start size)))
        (set-stretchy-dimensions! s-vector (list n)))
      n))))

;;; An instance of a program's subclass of <array> or <vector> that
;;; inherits no storage from the library -- not a <stretchy-vector> nor an
;;; array MAKE makes -- has no iteration protocol of its own: as in a
;;; compiled program, whose library reaches its elements by INITIAL-STATE,
;;; asking for them is the error that no initial-state method applies, not
;;; the elements of an empty vector.  Such a class's methods for the
;;; library's storage readers say so.

(defun storage-less-class-p (class)
  "Is CLASS a program's subclass of <array> with no storage from the
library?"
  (and *library-classes*
       (not (gethash class *library-classes*))
       (subclass? class <array>)
       (not (subclass? class <stretchy-vector>))
       (not (subclass? class <%general-array>))))

(defun storage-less-array-p (object)
  "Is OBJECT an instance of a program's subclass of <array> with no
storage from the library?"
  (and (instance? object) (storage-less-class-p (instance.class object))))

(setf *instance-getter-filter*
      (lambda (class getter method)
        (if (and (or (eq getter dylan/get-array-value)
                     (eq getter dylan/get-array-dimensions))
                 (storage-less-class-p class))
            (dylan%function->method
             (make-getter-param-list class)
             (lambda (array)
               (declare (ignore array))
               (dylan-call dylan/error "no applicable method for initial-state")))
            method)))
