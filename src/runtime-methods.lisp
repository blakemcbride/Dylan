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
;;;; Methods used in the Dylan environment
;;;;                                 (was Thomas's src/runtime-methods.scm)

(in-package #:dylan)

(declaim (ftype function check-integer-room)) ; runtime-collections.lisp
(declaim (ftype function library-initial-state library-next-state ; runtime-collections-iterate.lisp
                library-current-element library-current-key))

;;; Methods (not generically dispatched)
;;;
;;; DYLAN%FUNCTION->METHOD lives in generic.lisp -- it takes a Lisp
;;; function and converts it to a Dylan-callable procedure by ignoring the
;;; multiple-values and next-method arguments that come from Dylan.

(defparameter dylan/+
  (dylan%function->method
   only-rest-args
   (lambda (&rest rest-args)
     (if (null rest-args)
         0
         (let ((sum (car rest-args)))
           (dolist (x (cdr rest-args) sum)
             (setf sum (dylan-call dylan/binary+ sum x))))))))

(defparameter dylan/*
  (dylan%function->method
   only-rest-args
   (lambda (&rest rest-args)
     (if (null rest-args)
         1
         (let ((sum (car rest-args)))
           (dolist (x (cdr rest-args) sum)
             (setf sum (dylan-call dylan/binary* sum x))))))))

(defparameter dylan/-
  (dylan%function->method
   at-least-one-number
   (lambda (num &rest rest-num)
     (if (null rest-num)
         (dylan-call dylan/unary- num)    ; Chapter 14: extensible
         (let ((sum num))
           (dolist (x rest-num sum)
             (setf sum (dylan-call dylan/binary- sum x))))))))

(defparameter dylan//
  (dylan%function->method
   at-least-one-number
   (lambda (num &rest rest-num)
     (if (null rest-num)
         (dylan-call dylan/unary/ num)    ; Chapter 14: extensible
         (let ((sum num))
           (dolist (x rest-num sum)
             (setf sum (dylan-call dylan/binary/ sum x))))))))

(defparameter dylan/identity
  (dylan%function->method one-object #'identity))

;;; gensym (an extension, for macros -- chapter 16 of the user manual): a
;;; symbol no program can write, named from the optional prefix and a
;;; count.  The compiler to C's macros, whose bodies run here, use it too.
(defvar *gensym-count* 0)

(defparameter dylan/gensym
  (dylan%function->method
   only-rest-args
   (lambda (&rest args)
     (let ((prefix (if args (car args) "g")))
       (unless (and (null (cdr args)) (stringp prefix))
         (dylan%error "gensym -- takes one optional string, the start of the name"
                      args))
       (make-symbol (format nil "~a~d" prefix (incf *gensym-count*)))))))

;;; current-milliseconds (an extension, for timing; the compiler to C has
;;; it too): a clock in milliseconds from a fixed but arbitrary moment.
(defparameter dylan/current-milliseconds
  (dylan%function->method
   (make-param-list '() nil nil nil)
   (lambda ()
     (values (floor (* 1000 (get-internal-real-time)) internal-time-units-per-second)))))

(defparameter dylan/=
  (dylan%function->method
   at-least-two-objects
   ;; Chapter 9: true if every object is binary= to every other: each
   ;; pair once, the earlier first, until one fails, as the compiled
   ;; library compares them
   (lambda (obj1 obj2 &rest rest-objs)
     (bool (loop for (a . others) on (list* obj1 obj2 rest-objs)
                 always (every (lambda (b) (true? (dylan-call dylan/binary= a b)))
                               others))))))

(defparameter dylan//=
  (dylan%function->method
   two-objects
   (lambda (obj1 obj2) (bool (false? (dylan-call dylan/binary= obj1 obj2))))))

(defparameter dylan/<
  (dylan%function->method
   at-least-two-objects
   (lambda (obj1 obj2 &rest rest-objs)
     (bool (and (true? (dylan-call dylan/binary< obj1 obj2))
                (let ((prev-obj obj2))
                  (dolist (x rest-objs t)
                    (unless (true? (dylan-call dylan/binary< prev-obj x))
                      (return nil))
                    (setf prev-obj x))))))))

(defparameter dylan/>=
  (dylan%function->method
   at-least-two-objects
   (lambda (obj1 obj2 &rest rest-objs)
     (bool (and (false? (dylan-call dylan/binary< obj1 obj2))
                (let ((prev-obj obj2))
                  (dolist (x rest-objs t)
                    (when (true? (dylan-call dylan/binary< prev-obj x))
                      (return nil))
                    (setf prev-obj x))))))))

(defparameter dylan/>
  ;; Chapter 9: > and <= compare with binary< alone, "with appropriate
  ;; argument reordering": a > b is b < a, and a <= b is not b < a.
  (dylan%function->method
   at-least-two-objects
   (lambda (obj1 obj2 &rest rest-objs)
     (bool (and (true? (dylan-call dylan/binary< obj2 obj1))
                (let ((prev-obj obj2))
                  (dolist (x rest-objs t)
                    (unless (true? (dylan-call dylan/binary< x prev-obj))
                      (return nil))
                    (setf prev-obj x))))))))

(defparameter dylan/<=
  (dylan%function->method
   at-least-two-objects
   (lambda (obj1 obj2 &rest rest-objs)
     (bool (and (false? (dylan-call dylan/binary< obj2 obj1))
                (let ((prev-obj obj2))
                  (dolist (x rest-objs t)
                    (when (true? (dylan-call dylan/binary< x prev-obj))
                      (return nil))
                    (setf prev-obj x))))))))

(defun rest-method (dylan-callable)
  "DYLAN-CALLABLE, a Lisp function of the multiple-values vector, the next
method and any number of arguments, as a <method> of #rest alone, as the
compiled library's functional operations make: chapter 10's functions are
generic functions and methods."
  (dylan%dylan-callable->method (make-param-list '() nil t nil) dylan-callable))

(defparameter dylan/always
  (dylan%function->method
   one-object
   (lambda (obj)
     (rest-method (lambda (multiple-values next-method &rest args)
                    (declare (ignore multiple-values next-method args))
                    obj)))))

(defparameter dylan/id?
  (dylan%function->method
   at-least-two-objects
   (lambda (obj1 obj2 &rest others)
     (bool (and (id? obj1 obj2)
                (every (lambda (x) (id? obj1 x)) others))))))

(defparameter dylan/min
  (dylan%function->method
   at-least-one-real
   (lambda (real1 &rest others)
     ;; N.B. the Scheme compared REAL1 rather than MIN-SO-FAR here (and
     ;; likewise in DYLAN/MAX below); fixed.
     (let ((min-so-far real1))
       (dolist (x others min-so-far)
         (setf min-so-far
               ;; Of equal arguments the first is kept, as in a
               ;; compiled program.
               (if (true? (dylan-call dylan/binary< x min-so-far)) x min-so-far)))))))

(defparameter dylan/max
  (dylan%function->method
   at-least-one-real
   (lambda (real1 &rest others)
     ;; N.B. as in DYLAN/MIN, the Scheme compared REAL1 rather than
     ;; MAX-SO-FAR; fixed.
     (let ((max-so-far real1))
       (dolist (x others max-so-far)
         (setf max-so-far
               (if (false? (dylan-call dylan/binary< max-so-far x)) max-so-far x)))))))

(defun reduce (l fn init-value)
  (let ((value init-value))
    (dolist (x l value)
      (setf value (funcall fn x value)))))

;;; Chapter 14: with no arguments lcm is 1 and gcd 0, with one each answers
;;; it, and otherwise the arguments are combined left to right.

(defparameter dylan/lcm
  (dylan%function->method
   only-rest-args
   (lambda (&rest args)
     ;; From the first argument, so that binary-lcm sees only arguments,
     ;; whose classes a program's own methods may be for.
     (if (null args)
         1
         (reduce (cdr args)
                 (lambda (x value) (dylan-call dylan/binary-lcm value x))
                 (car args))))))

(defparameter dylan/gcd
  (dylan%function->method
   only-rest-args
   (lambda (&rest args)
     (if (null args)
         0
         (reduce (cdr args)
                 (lambda (x value) (dylan-call dylan/binary-gcd value x))
                 (car args))))))

;;; Special functions

(defparameter dylan/values
  (lambda (multiple-values? next-method &rest values)
    (declare (ignore next-method))
    (if (not multiple-values?)
        (if (null values) dylan%false (car values))
        ;; Every place is set, those beyond the values given to #f: the
        ;; vector may hold values from before -- from the values an
        ;; unwind-protect's cleanup interrupted by taking an exit.
        (let ((last-loc (- (length multiple-values?) 1)))
          (do ((index 0 (+ index 1))
               (rest values (cdr rest)))
              ((= index last-loc)
               (setf (aref multiple-values? last-loc) rest)
               multiple-values?)        ; Return vector itself.  See BIND
            (setf (aref multiple-values? index)
                  (if rest (car rest) dylan%false)))))))

(defparameter dylan/not
  (make-dylan-callable (lambda (object) (bool (false? object))) 1))

;;; Generic functions

(defun representation-checked (param-list operation)
  "OPERATION, or, when PARAM-LIST is ONE-CLASS or ONE-SLOT, OPERATION
after a check that its argument is a class or slot descriptor itself: an
instance of a program's subclass of <class> or <slot-descriptor> has none
of their contents, so is not one, as in the compiled library."
  (cond ((null operation) nil)
        ((member param-list (list one-class any-class))
         (lambda (class)
           (unless (class? class)
             (dylan-call dylan/error "not a class: ~s" class))
           (funcall operation class)))
        ((member param-list (list one-slot any-slot))
         (lambda (slot)
           (unless (slot? slot)
             (dylan-call dylan/error "not a slot descriptor: ~s" slot))
           (funcall operation slot)))
        (t operation)))

(defun check-symbol-representation (name)
  "Signal an error unless NAME is a symbol or keyword itself, not an
instance of a program's subclass of <symbol> or <keyword>."
  (unless (symbolp name)
    (dylan-call dylan/error "not a symbol or keyword: ~s" name)))

(defun dylan%generic-fn (name param-list lisp-operation)
  "LISP-OPERATION can be NIL, meaning \"no methods initially available\"."
  (setf lisp-operation (representation-checked param-list lisp-operation))
  (let ((generic-function
          (dylan%create-generic-function name
                                         (param-list.nrequired param-list)
                                         (param-list.keys param-list)
                                         (param-list.rest? param-list))))
    (when lisp-operation
      (add-method generic-function
                  (dylan%function->method param-list lisp-operation)))
    generic-function))

(defun required-init-keywords (class)
  "The required init keywords of CLASS's slots.  They are cached as
(EPOCH SLOTS . KEYWORDS), good while *CLASS-STRUCTURE-EPOCH* (advanced
when a class is rebuilt or a slot added) and the slots vector stay the
same."
  (let ((cached (class.required-init-keywords class)))
    (if (and cached
             (eql (car cached) *class-structure-epoch*)
             (eq (cadr cached) (class.slots class)))
        (cddr cached)
        (let ((keywords '()))
          (map nil (lambda (slot)
                     (let ((k (and slot (slot-storage slot)
                                   (slot.required-init-keyword
                                    (slot-storage slot)))))
                       (when k (push k keywords))))
               (class.slots class))
          ;; In the slots' order, so that the first missing is named
          (setf keywords (nreverse keywords))
          (setf (class.required-init-keywords class)
                (list* *class-structure-epoch* (class.slots class) keywords))
          keywords))))

(defvar *library-makers* (make-hash-table :test 'eq)
  "For each library class whose instances the method of make on <class>
makes in a way of its own, the function that makes one, called as make
is.  The compiled library's make has no methods for them, so that a
program's method on one of them adds a method in both (Bugs10 B19).")

(defun dylan%make-<object> (class &rest rest)
  (unless (class? class)
    (dylan-call dylan/error "not a class: ~s" class))
  (let ((maker (gethash class *library-makers*)))
    (when maker
      (return-from dylan%make-<object> (apply maker class rest))))
  (dylan%keyword-validate nil rest t)
  (when (class.abstract? class)
    (dylan-call dylan/error "cannot make an instance of this class: ~s" class))
  ;; MIT Scheme's (MAKE-VECTOR n) left the elements #F, and the slot
  ;; initialisation relies on that for the slots it does not touch.
  (let ((instance-data (make-array (class.instance-data-size class)
                                   :initial-element nil))
        (slots (class.slots class)))
    (let ((required (required-init-keywords class)))
      (dolist (k required)
        (dylan%find-keyword
         rest k (lambda ()
                  (dylan-call dylan/error
                              "make: the required init-keyword is missing: ~s" k))))
      (vector-iterate slots
                      (lambda (i slot)
                        (declare (ignore i))
                        (when slot
                          (initialize-slot! slot rest instance-data
                                            '(instance)))))
      (let ((result (make-dylan-instance class nil instance-data)))
        (check-make-keywords class result rest)
        (add-new-to-population! (class.instances class) result)
        (dylan-apply dylan/initialize result rest)
        result))))

(defun check-make-keywords (class instance arguments)
  "Chapters 6 and 11: it is an error to pass MAKE a keyword that neither
an init-keyword of CLASS's slots nor an applicable INITIALIZE method other
than the default accepts."
  (let ((handled (let ((methods
                   ;; Not the default, on <object>, which takes any keywords
                   (remove-if (lambda (m)
                               (and (eq (car (method.specializers m)) <object>)
                                    (not (param-list.rest? (method.param-list m)))
                                    (not (consp (param-list.keys (method.param-list m))))))
                             (sorted-applicable-methods
                              (generic-function.methods dylan/initialize)
                              (list instance)))))
                   (and methods (handled-keywords methods)))))
    (unless (member handled '(:any t))
      (loop for (key nil) on arguments by #'cddr
            unless (or (member key handled)
                       (some (lambda (slot)
                               ;; A filtered slot takes the keyword of the
                               ;; stored slot it filters.
                               (let ((slot (and slot (or (slot.filtered slot) slot))))
                                 (and slot
                                      (or (eq key (slot.init-keyword slot))
                                          (eq key (slot.required-init-keyword slot))))))
                             (coerce (class.slots class) 'list)))
              do (dylan-call dylan/error "keyword argument not accepted: ~s" key)))))

(defparameter dylan/make
  (dylan%generic-fn 'make
                    (make-param-list `((class ,<class>)) nil nil :any)
                    #'dylan%make-<object>))

;;; The compiled library's make has methods of its own for these abstract
;;; classes (Bugs10 B19).
(dolist (class (list <condition> <serious-condition> <error> <warning> <restart> <stream>))
  (add-method
   dylan/make
   (dylan%function->method
    (make-param-list `((class ,(dylan%make-singleton class))) nil nil :any)
    (lambda (class &rest rest)
      (declare (ignore rest))
      (dylan-call dylan/error "cannot make an instance of this class: ~s" class)))))

(defparameter dylan/initialize
  (dylan%generic-fn 'initialize
                    (make-param-list `((object ,<object>)) nil nil :any)
                    (lambda (instance &rest rest)
                      (declare (ignore rest))
                      instance)))

(defun library-slot-initialized? (instance getter)
  "Whether the slot GETTER reads of INSTANCE is initialized, as the
library answers it: a Dylan boolean.  Any getter: one that reads no slot
of the instance is an error."
  (multiple-value-bind (singleton-slot singleton)
      (object-singleton-slot instance getter)
  (let* ((class (get-type instance))
         (the-slot (or singleton-slot
                       (same-slot-getter-in-slot-vector->slot
                        getter (class.slots class)))))
    ;; Chapter 6: an error if the getter does not access a slot.
    (unless the-slot
      (dylan-call dylan/error
                  "slot-initialized?: the getter does not read a slot of the object: ~s"
                  instance))
    (bool (not (eq *the-uninitialized-slot-value*
             (case (slot.allocation the-slot)
               ((virtual constant) 'initialized)
               ((class) (let ((data-loc (slot.data-location the-slot)))
                          (aref (class.class-data (car data-loc))
                                (cdr data-loc))))
               ((each-subclass) (aref (class.class-data class)
                                      (slot.data-location the-slot)))
               ((instance)
                (if (or singleton-slot (instance? instance))
                    (aref (if singleton-slot
                              (singleton.extra-slot-values singleton)
                              (instance.data instance))
                          (slot.data-location the-slot))
                    (native-slot-initialized instance getter the-slot)))
               (t (dylan-call dylan/error
                              "slot-initialized? -- bad allocation"
                              (slot.allocation the-slot)
                              instance getter class)))))))))

(defparameter dylan/slot-initialized?
  (dylan%generic-fn
   'slot-initialized?
   (make-param-list `((instance ,<object>) (getter ,<object>))
                    nil nil nil)
   #'library-slot-initialized?))

;;; Arithmetic

(defparameter dylan/odd?
  (dylan%generic-fn 'odd? one-integer (boolean-function #'oddp)))
(defparameter dylan/even?
  (dylan%generic-fn 'even? one-integer (boolean-function #'evenp)))
(defparameter dylan/zero?
  (dylan%generic-fn 'zero? one-number (boolean-function #'zerop)))
(defparameter dylan/positive?
  (dylan%generic-fn 'positive? one-real (boolean-function #'plusp)))
(defparameter dylan/negative?
  (dylan%generic-fn 'negative? one-real (boolean-function #'minusp)))
;;; A program's own subclass of <number> has none of the library's
;;; representations: the library's methods of these generic functions, on
;;; the numbers it has, do not apply to its instances, as in a compiled
;;; program, whose methods are on <real> and its subclasses.

(defun no-number-method (name)
  (dylan-call dylan/error (format nil "no applicable method for ~(~a~)" name)))

(defun host-numbers-1 (name function)
  "FUNCTION of one number, for the generic function NAME: no method
applies to an instance of a program's subclass of <number>."
  (lambda (x) (if (instance? x) (no-number-method name) (funcall function x))))

;;; The library's methods of abs, the trigonometric and hyperbolic
;;; functions, exp, log, expt, sqrt and those that take a number apart are
;;; on <real>, as the compiled library's are, so that a program's method on
;;; <number> is less specific in both; complex numbers, which only this
;;; implementation has, have methods of their own (Bugs10 B19).

(defun real-generic-fn (name nrequired function)
  "The generic function NAME of NREQUIRED numbers, 1 or 2, whose method
on <real>s, and on any of them complex, is FUNCTION."
  (let ((generic-function
          (dylan%generic-fn name (if (= nrequired 1) one-real two-reals) function)))
    (dolist (classes (if (= nrequired 1)
                         (list (list <complex>))
                         (list (list <complex> <number>) (list <real> <complex>)))
                     generic-function)
      (add-method generic-function
                  (dylan%function->method
                   (make-param-list (loop for class in classes
                                          for i from 1
                                          collect (list (intern (format nil "NUMBER-~d" i)) class))
                                    nil nil nil)
                   function)))))

(defun host-numbers-2 (name function)
  "FUNCTION of two numbers, for the generic function NAME: no method
applies to an instance of a program's subclass of <number>."
  (lambda (x y)
    (if (or (instance? x) (instance? y)) (no-number-method name) (funcall function x y))))

(defparameter dylan/integral?
  ;; True of any number with an integer value, as Scheme's INTEGER?
  ;; (2.0 included).  On <rational> and <float>, as in the compiled
  ;; library, and on <complex> (Bugs10 B19).
  (let ((integral (host-numbers-1 'integral?
                                  (lambda (number)
                                    (bool (or (integerp number)
                                              (and (floatp number)
                                                   (ignore-errors
                                                    (= number (ffloor number))))))))))
    (let ((generic-function
            (dylan%generic-fn 'integral? (make-param-list `((number ,<rational>)) nil nil nil)
                              integral)))
      (dolist (class (list <float> <complex>) generic-function)
        (add-method generic-function
                    (dylan%function->method
                     (make-param-list `((number ,class)) nil nil nil)
                     integral))))))

;;; Chapter 14: abs, the trigonometric and hyperbolic functions, exp, log,
;;; expt and sqrt are as defined in Common Lisp -- so the square root of an
;;; exact number is a float, even (sqrt 25).  The manual's own examples
;;; (chapters 4, 10 and 17) show these functions answering double-floats
;;; for exact arguments, (sqrt 2) being 1.4142135623730951, so exact
;;; arguments are made double-floats first: Common Lisp's rule with
;;; double-float as the default format.  (The Scheme followed Scheme, where
;;; (sqrt 25) is an exact 5.)

(defun ->inexact-argument (number)
  (typecase number
    (rational (float number 1d0))
    ((complex rational) (coerce number '(complex double-float)))
    (t number)))

(defun ->inexact-arguments (numbers)
  "NUMBERS made ready for an irrational function.  When all are exact
they become double-floats; when some are floats, the exact ones are left
to Common Lisp's contagion, which makes them floats of the others'
format, so that (expt 2.0s0 2) and (atan2 1.0s0 1) answer single-floats."
  (if (some (lambda (n) (or (floatp n) (and (complexp n) (floatp (realpart n)))))
            numbers)
      numbers
      (mapcar #'->inexact-argument numbers)))

(defun inexact-function (fn)
  (lambda (&rest numbers) (apply fn (->inexact-arguments numbers))))

;;; A real argument outside the real domain of the function is an error,
;;; as in a compiled program, which has no complex numbers: (sqrt -4) is
;;; not #c(0.0 2.0).  Complex arguments, which only this implementation
;;; has, still give complex results.  The test is made on the argument as
;;; a float, as the compiled program makes it.

(defvar *extended-float-arguments* nil
  "While an <extended-float> method calls its generic function again on
the doubles its arguments hold, the arguments as they were given, for the
message of a domain error.")

(defun domain-error (message position number)
  (let ((given (nth position *extended-float-arguments*)))
    (dylan-call dylan/error message
                (if (and (extended-float? given)
                         (eql (extended-float-value given) number))
                    given
                    number))))

(defun real-domain-function (fn bad message)
  "The irrational function FN of one argument, made an error, with MESSAGE,
for a real argument at which BAD is true."
  (let ((inexact (inexact-function fn)))
    (lambda (number)
      (when (and (realp number) (funcall bad (->inexact-argument number)))
        (domain-error message 0 number))
      (funcall inexact number))))

(defun complex-magnitude (number)
  "ABS, with an exact complex argument made inexact first, as for the other
irrational functions; an exact real stays exact."
  (abs (if (complexp number) (->inexact-argument number) number)))

(defparameter dylan/abs (real-generic-fn 'abs 1 (host-numbers-1 'abs #'complex-magnitude)))
(defparameter dylan/sin (real-generic-fn 'sin 1 (host-numbers-1 'sin (inexact-function #'sin))))
(defparameter dylan/cos (real-generic-fn 'cos 1 (host-numbers-1 'cos (inexact-function #'cos))))
(defparameter dylan/tan (real-generic-fn 'tan 1 (host-numbers-1 'tan (inexact-function #'tan))))
(defparameter dylan/asin
  (real-generic-fn 'asin 1
                    (host-numbers-1 'asin
                                    (real-domain-function #'asin (lambda (x) (> (abs x) 1))
                                                          "asin: the result would be complex: ~s"))))
(defparameter dylan/acos
  (real-generic-fn 'acos 1
                    (host-numbers-1 'acos
                                    (real-domain-function #'acos (lambda (x) (> (abs x) 1))
                                                          "acos: the result would be complex: ~s"))))
(defparameter dylan/atan
  (real-generic-fn 'atan 1 (host-numbers-1 'atan (inexact-function #'atan))))
(defparameter dylan/atan2
  (real-generic-fn 'atan2 2 (host-numbers-2 'atan2 (inexact-function #'atan))))
(defparameter dylan/exp (real-generic-fn 'exp 1 (host-numbers-1 'exp (inexact-function #'exp))))
(defparameter dylan/log
  (real-generic-fn 'log 1
                    (host-numbers-1 'log
                                    (real-domain-function #'log (lambda (x) (<= x 0))
                                                          "log: the argument must be positive: ~s"))))
(defparameter dylan/expt
  ;; Exact for an exact base, real or complex, and integer power, as in
  ;; Common Lisp (chapter 14).
  (real-generic-fn 'expt 2
                    (host-numbers-2 'expt
                    (lambda (base power)
                      (cond ((and (integerp power)
                                  (or (rationalp base)
                                      (and (complexp base) (rationalp (realpart base)))))
                             ;; The result's parts take up to (B-1) bits
                             ;; for each of the power's
                             (let ((b (loop for part in (if (complexp base)
                                                            (list (realpart base) (imagpart base))
                                                            (list base))
                                            maximize (max (integer-length (numerator part))
                                                          (integer-length (denominator part))))))
                               (when (> b 1)
                                 (check-integer-room (* (abs power) (1- b)))))
                             (expt base power))
                            ((and (realp base) (realp power)
                                  (minusp base)
                                  (let ((y (->inexact-argument power)))
                                    (/= y (ffloor y))))
                             (domain-error "expt: the result would be complex: ~s"
                                           0 base))
                            (t (apply #'expt
                                      (->inexact-arguments (list base power)))))))))
(defparameter dylan/sqrt
  (real-generic-fn 'sqrt 1
                    (host-numbers-1 'sqrt
                                    (real-domain-function #'sqrt #'minusp
                                                          "sqrt: the result would be complex: ~s"))))

(defun real-quotient (real1 real2)
  "REAL1 divided by REAL2 for floor/ and its family: a division by zero
when REAL2 is zero, a float or not, as in the compiler to C -- not the
host's invalid operation for zero by zero."
  (if (zerop real2)
      (error 'division-by-zero :operation '/ :operands (list real1 real2))
      (/ real1 real2)))

(defparameter dylan/modulo
  ;; floor/'s remainder, by the library's own arithmetic, not a program's
  ;; floor/ (Bugs02 B10), as remainder is truncate/'s
  (dylan%generic-fn 'modulo two-reals
                    (lambda (real1 real2)
                      (- real1 (* real2 (floor (real-quotient real1 real2)))))))

(defparameter dylan/remainder
  (dylan%generic-fn 'remainder two-reals
                    (lambda (real1 real2)
                      (- real1 (* real2 (truncate (real-quotient real1 real2)))))))

(defparameter dylan/unary- (dylan%generic-fn 'unary- one-number #'-))
(defparameter dylan/unary/ (dylan%generic-fn 'unary/ one-number #'/))

(defparameter dylan/binary+ (dylan%generic-fn 'binary+ two-numbers #'+))
(defparameter dylan/binary* (dylan%generic-fn 'binary* two-numbers #'*))
(defparameter dylan/binary- (dylan%generic-fn 'binary- two-numbers #'-))
(defparameter dylan/binary/ (dylan%generic-fn 'binary/ two-numbers #'/))

;;; Class stuff

;;; Chapter 11: all-superclasses, direct-superclasses and slot-descriptors
;;; answer an empty sequence for a sealed class.

(defparameter dylan/all-superclasses
  (dylan%generic-fn 'all-superclasses any-class
                    (lambda (class)
                      (if (class.sealed? class)
                          '()
                          (map-over-all-superclasses! class #'identity)))))

(defparameter dylan/direct-superclasses
  (dylan%generic-fn 'direct-superclasses any-class
                    (lambda (class)
                      (if (class.sealed? class)
                          '()
                          (class.superclasses class)))))

(defparameter dylan/setter/direct-superclasses/
  (dylan%generic-fn 'setter/direct-superclasses/
                    (make-param-list `((class ,<class>)
                                       (new-superclass-list ,<sequence>))
                                     nil nil nil)
                    #'dylan%set-direct-superclasses))

(defparameter dylan/direct-subclasses
  (dylan%generic-fn 'direct-subclasses any-class
                    (lambda (class)
                      ;; In the order defined, as the compiler to C has them
                      (reverse (population->list (class.subclasses class))))))

;;; instance?, subclass? and slot-value each have one method, of two
;;; objects, which checks them, as in the compiled library.

;;; Chapters 4, 6 and 13: a singleton is a type too.
;;; The library's own functions call LIBRARY-INSTANCE?, GET-TYPE and
;;; LIBRARY-SLOT-INITIALIZED?, the methods it gives instance?,
;;; object-class and slot-initialized?, not the generic functions, to which
;;; a program may add methods: as the compiled library calls its
;;; primitives (Bugs08 L5).

(defun library-instance? (obj type)
  "Whether OBJ is an instance of TYPE, as the library answers it: a Dylan
boolean."
  (cond ((class? type) (bool (subclass? (get-type obj) type)))
        ((singleton? type) (bool (id? obj (singleton.object type))))
        (t (dylan-call dylan/error "not a class or singleton: ~s" type))))

(defparameter dylan/instance?
  (dylan%generic-fn 'instance? two-objects #'library-instance?))

(defparameter dylan/subclass?
  (dylan%generic-fn 'subclass? two-objects
                    (lambda (class-1 class-2)
                      (dolist (class (list class-1 class-2))
                        (unless (class? class)
                          (dylan-call dylan/error "not a class: ~s" class)))
                      (bool (subclass? class-1 class-2)))))

(defparameter dylan/object-class
  (dylan%generic-fn 'object-class one-object #'get-type))

(defvar *private-slot-getters* (make-hash-table :test 'eq)
  "The getters of the runtime's own slots, which no program can name:
slot-descriptors leaves them out, as a compiled program does.")

(defparameter dylan/slot-descriptors
  (dylan%generic-fn 'slot-descriptors one-class
                    (lambda (class)
                      (if (class.sealed? class)
                          (vector)
                          ;; REMOVE-SLOT leaves empty entries behind.
                          (map 'vector #'slot-original
                               (remove-if (lambda (slot)
                                            (or (null slot)
                                                (gethash (slot.getter slot)
                                                         *private-slot-getters*)))
                                          (class.slots class)))))))

(defun slot-of-sealed-class? (slot)
  "Whether SLOT was added to a class that is now sealed."
  (let ((owner (slot.owner (slot-original slot))))
    (and (class? owner) (class.sealed? owner))))

;;; Chapter 11: #f for a slot in a sealed class.
(defparameter dylan/slot-getter
  (dylan%generic-fn 'slot-getter any-slot
                    (lambda (slot)
                      (if (slot-of-sealed-class? slot)
                          dylan%false
                          (or-false (slot.getter slot))))))
(defparameter dylan/slot-setter
  (dylan%generic-fn 'slot-setter any-slot
                    (lambda (slot)
                      (if (or (slot-of-sealed-class? slot)
                              ;; Chapter 6: a constant slot has no setter.
                              (eq (slot.allocation slot) 'constant))
                          dylan%false
                          (or-false (slot.setter slot))))))
(defparameter dylan/slot-type
  ;; A slot made without a type -- the predefined conditions' -- is of
  ;; type <object>.
  (dylan%generic-fn 'slot-type any-slot
                    (lambda (slot) (or (slot.type slot) <object>))))
(defparameter dylan/slot-allocation
  (dylan%generic-fn 'slot-allocation any-slot #'slot.allocation))

(defun host-real (x)
  "The real X as Common Lisp compares it: an <extended-float> as the
double-float it holds."
  (if (extended-float? x) (extended-float-value x) x))

(defparameter dylan/binary<
  ;; On two <real>s, as in the compiled library, so that a program's
  ;; method replaces or adds to the same method in both; an
  ;; <extended-float> is compared here, not by a method of its own (Bugs10
  ;; B1).
  (dylan%generic-fn 'binary< two-reals
                    (host-numbers-2 'binary<
                                    (lambda (x y) (bool (< (host-real x) (host-real y)))))))

;;; Chapter 9: characters compare by their codes, so case is significant.
(add-method dylan/binary<
            (dylan%function->method
             (make-param-list `((char-1 ,<character>) (char-2 ,<character>))
                              nil nil nil)
             (boolean-function #'char<)))

(defparameter dylan/binary=
  ;; Use EQ if the objects are not of the same class.
  (dylan%generic-fn 'binary= two-objects (boolean-function #'eq)))

(add-method dylan/binary=
            (dylan%function->method
             two-numbers
             ;; A program's own subclass of <number> is none of the
             ;; library's numbers: its instances are = as objects are.
             (lambda (x y)
               (bool (if (or (instance? x) (instance? y)) (eq x y) (= x y))))))

(defparameter dylan/as-lowercase
  ;; Takes <character>s or <string>s.
  (dylan%generic-fn 'as-lowercase one-object nil))

(add-method dylan/as-lowercase
            (dylan%function->method one-char #'char-downcase))

(defparameter dylan/as-uppercase
  ;; Takes <character>s or <string>s.
  (dylan%generic-fn 'as-uppercase one-object nil))

(add-method dylan/as-uppercase
            (dylan%function->method one-char #'char-upcase))

;;; =HASH (chapter 9): objects that are = must hash alike.  Objects that
;;; binary= compares with id? hash by identity; numbers by value (so that 1
;;; and 1.0 agree); collections by their elements, since collections are =
;;; when their keys and elements are (so a string and a list of the same
;;; characters hash alike).  The Scheme had methods for reals only, so
;;; tables could not hold symbol or string keys.

(defvar *object-ids*
  #+sbcl (make-hash-table :test 'eq :weakness :key :synchronized nil)
  #-sbcl (make-hash-table :test 'eq))
(defvar *next-object-id* 0)

(defun object-id (object)
  (or (gethash object *object-ids*)
      (setf (gethash object *object-ids*) (incf *next-object-id*))))

(defun combine-hash (hash1 hash2)
  (logand (+ (* 31 hash1) hash2) most-positive-fixnum))

(declaim (inline mix64))
(defun mix64 (x)
  "X's 64 bits mixed, each bit of the result depending on all of X's (the
MurmurHash3 finalizer, as mix64 in runtime/c/library.c)."
  (declare (type (unsigned-byte 64) x))
  (setf x (logxor x (ash x -33)))
  (setf x (ldb (byte 64 0) (* x #xFF51AFD7ED558CCD)))
  (setf x (logxor x (ash x -33)))
  (setf x (ldb (byte 64 0) (* x #xC4CEB9FE1A85EC53)))
  (logxor x (ash x -33)))

(defun entry-hash (key-hash element-hash)
  "A key and its element's part of a collection's =hash: their hashes
mixed, below 2^56, as entry_hash in the compiled library mixes them.  A
sum of these spreads over a table's buckets; terms that combine the two
linearly cancel, as those of (i i) do."
  (ldb (byte 56 0)
       (mix64 (logxor (ldb (byte 64 0) (* (ldb (byte 64 0) key-hash) #x9E3779B97F4A7C15))
                      (ldb (byte 64 0) element-hash)))))

;;; The final cdr of LIST when it is a dotted list; NIL when it is a
;;; proper or circular one.
(defun dotted-list-tail (list)
  (let ((slow list) (fast list))
    (loop
      (loop repeat 2 do
        (cond ((null fast) (return-from dotted-list-tail nil))
              ((atom fast) (return-from dotted-list-tail fast))
              (t (setf fast (cdr fast)))))
      (setf slow (cdr slow))
      (when (eq slow fast) (return nil)))))

(defparameter dylan/=hash
  (dylan%generic-fn '=hash one-object
                    (lambda (object)
                      (if (or (symbolp object) (characterp object))
                          (sxhash object)
                          (object-id object)))))

(defun real-hash (real)
  (cond ((integerp real) (sxhash real))
        ((and (floatp real) (not (ignore-errors (rational real))))
         0)                             ; Infinities and NaNs
        (t (sxhash (rational real)))))

;;; =hash has methods on the classes the compiled library's are on, so
;;; that a program's method replaces or adds to the same method in both
;;; (Bugs10 B1): <object>, <number> (an <extended-float> too),
;;; <character>, and <collection>, <sequence>, <pair>, <byte-string>,
;;; <unicode-string> and <range>, which hash alike.

(add-method dylan/=hash
            (dylan%function->method
             one-number
             (lambda (number)
               (cond ((complexp number)
                      (combine-hash (real-hash (realpart number))
                                    (real-hash (imagpart number))))
                     ((extended-float? number) (real-hash (extended-float-value number)))
                     ;; A program's own subclass of <number>
                     ((instance? number)
                      (dylan-call dylan/error "not a number: ~s" number))
                     (t (real-hash number))))))

(add-method dylan/=hash
            (dylan%function->method
             (make-param-list `((character ,<character>)) nil nil nil)
             ;; An instance of a program's subclass of <character> is = only
             ;; to itself.
             (lambda (character)
               (if (characterp character) (sxhash character) (object-id character)))))

(defun collection-hash (collection)
  "The =hash of COLLECTION, of any class.  Collections are = when their
keys and elements are (chapter 12), whatever their classes -- a list, a
vector and a table can all be = -- so every collection hashes its
key/element pairs, independent of iteration order.  An unbounded
collection is = only to one with the same elements, so its first two
elements are enough, and hashing them terminates.  A dotted list is = only
to one with = elements and final tail, so it hashes as though its tail
were one more element."
  (dylan%check-runtime-stack)
  (flet ((entry (key element)
           (entry-hash (dylan-call dylan/=hash key)
                       (dylan-call dylan/=hash element))))
    (if (and (consp collection) (dotted-list-tail collection))
        (let ((hash 0) (index 0))
          (loop for rest = collection then (cdr rest)
                while (consp rest)
                do (setf hash (ldb (byte 56 0) (+ hash (entry index (car rest)))))
                   (incf index)
                finally (return (ldb (byte 56 0) (+ hash (entry index rest))))))
        (let ((hash 0)
              (index 0)
              (sequence? (true? (library-instance? collection <sequence>)))
              (limit (if (collection-size collection) nil 2)))
          ;; One of the library's own collections is read as
          ;; the library reads it, not by a program's methods
          ;; on the iteration protocol (Bugs09 L4), as the
          ;; compiled library reads it
          (loop for state = (library-initial-state collection)
                  then (library-next-state collection state)
                while (and (true? state) (or (null limit) (< index limit)))
                do (let ((key (if sequence?
                                  index
                                  (library-current-key collection state))))
                     (setf hash (ldb (byte 56 0)
                                     (+ hash (entry key (library-current-element
                                                         collection state)))))
                     (incf index)))
          hash))))

(dolist (class (list <collection> <sequence> <pair> <byte-string> <unicode-string> <range>))
  (add-method dylan/=hash
              (dylan%function->method
               (make-param-list `((collection ,class)) nil nil nil)
               #'collection-hash)))

(defparameter dylan/floor (dylan%generic-fn 'floor one-real nil))

(add-method
 dylan/floor
 (dylan%dylan-callable->method
  one-real
  (lambda (multiple-values next-method num)
    (declare (ignore next-method))
    (dylan-mv-call dylan/values multiple-values
                   (floor num) (- num (floor num))))))

(defparameter dylan/ceiling (dylan%generic-fn 'ceiling one-real nil))

(add-method
 dylan/ceiling
 (dylan%dylan-callable->method
  one-real
  (lambda (multiple-values next-method num)
    (declare (ignore next-method))
    (dylan-mv-call dylan/values multiple-values
                   (ceiling num) (- num (ceiling num))))))

(defparameter dylan/truncate (dylan%generic-fn 'truncate one-real nil))

(add-method
 dylan/truncate
 (dylan%dylan-callable->method
  one-real
  (lambda (multiple-values next-method num)
    (declare (ignore next-method))
    (dylan-mv-call dylan/values multiple-values
                   (truncate num) (- num (truncate num))))))

(defparameter dylan/round (dylan%generic-fn 'round one-real nil))

(add-method
 dylan/round
 (dylan%dylan-callable->method
  one-real
  (lambda (multiple-values next-method num)
    (declare (ignore next-method))
    (dylan-mv-call dylan/values multiple-values
                   (round num) (- num (round num))))))

(defparameter dylan/floor/ (dylan%generic-fn 'floor/ two-reals nil))

(add-method
 dylan/floor/
 (dylan%dylan-callable->method
  two-reals
  (lambda (multiple-values next-method real1 real2)
    (declare (ignore next-method))
    (let ((floor-div-result (floor (real-quotient real1 real2))))
      (dylan-mv-call dylan/values multiple-values
                     floor-div-result
                     (- real1 (* real2 floor-div-result)))))))

(defparameter dylan/ceiling/ (dylan%generic-fn 'ceiling/ two-reals nil))

(add-method
 dylan/ceiling/
 (dylan%dylan-callable->method
  two-reals
  (lambda (multiple-values next-method real1 real2)
    (declare (ignore next-method))
    (let ((ceiling-div-result (ceiling (real-quotient real1 real2))))
      (dylan-mv-call dylan/values multiple-values
                     ceiling-div-result
                     (- real1 (* real2 ceiling-div-result)))))))

(defparameter dylan/truncate/ (dylan%generic-fn 'truncate/ two-reals nil))

(add-method
 dylan/truncate/
 (dylan%dylan-callable->method
  two-reals
  (lambda (multiple-values next-method real1 real2)
    (declare (ignore next-method))
    (let ((truncate-div-result (truncate (real-quotient real1 real2))))
      (dylan-mv-call dylan/values multiple-values
                     truncate-div-result
                     (- real1 (* real2 truncate-div-result)))))))

(defparameter dylan/round/ (dylan%generic-fn 'round/ two-reals nil))

(add-method
 dylan/round/
 (dylan%dylan-callable->method
  two-reals
  (lambda (multiple-values next-method real1 real2)
    (declare (ignore next-method))
    (let ((round-div-result (round (real-quotient real1 real2))))
      (dylan-mv-call dylan/values multiple-values
                     round-div-result
                     (- real1 (* real2 round-div-result)))))))

(defparameter dylan/add-method
  (let* ((params (make-param-list
                  `((generic-function ,<generic-function>) (method ,<method>))
                  nil nil nil))
         (generic-function (dylan%generic-fn 'add-method params nil)))
    (add-method
     generic-function
     (dylan%make-method
      params
      (lambda (multiple-values next-method generic-function method)
        (declare (ignore next-method))
        (add-method generic-function method
                    (lambda (new old)
                      (dylan-mv-call dylan/values multiple-values
                                     new (or-false old)))))))
    generic-function))

(defparameter dylan/shallow-copy
  (dylan%generic-fn
   'shallow-copy one-object
   (lambda (obj)
     ;; Chapter 11: a new object with the same contents, made by calling
     ;; make on the class-for-copy of OBJ -- for an instance of a program's
     ;; class, most often its own class, the same slot values; another
     ;; class's instance gets the values of the instance slots the two
     ;; classes share.  The collections have methods of their own.
     (let ((for-copy (library-class-for-copy obj)))
       (cond ((not (eq for-copy (get-type obj)))
              (copy-shared-slots obj (dylan-call dylan/make for-copy)))
             ((instance? obj)
              (let* ((class (instance.class obj))
                     (copy (make-dylan-instance class nil (copy-seq (instance.data obj)))))
                (add-new-to-population! (class.instances class) copy)
                copy))
             (t (dylan-call dylan/error "shallow-copy: cannot copy: ~s" obj)))))))

;;; A stream is not copied, by methods on the compiled library's two
;;; classes of streams (Bugs10 B19).
(dolist (class (list <%fd-stream> <string-stream>))
  (add-method
   dylan/shallow-copy
   (dylan%function->method
    (make-param-list `((stream ,class)) nil nil nil)
    (lambda (stream) (dylan-call dylan/error "shallow-copy: cannot copy: ~s" stream)))))

(defun copy-shared-slots (from to)
  "Give TO the values of FROM's initialized instance slots that TO's
class has too: TO."
  (let ((shared (coerce (dylan-call dylan/slot-descriptors (get-type to)) 'list)))
    (loop for sd across (dylan-call dylan/slot-descriptors (get-type from))
          when (and (eq (slot.allocation sd) 'instance)
                    (member sd shared)
                    (true? (library-slot-initialized? from
                                       (dylan-call dylan/slot-getter sd))))
            do (dylan-call dylan/setter/slot-value/ to sd (dylan-call dylan/slot-value from sd)))
    to))

(defparameter dylan/binary-gcd (dylan%generic-fn 'binary-gcd two-integers #'gcd))
(defparameter dylan/binary-lcm (dylan%generic-fn 'binary-lcm two-integers #'lcm))

;;; As in R4RS: an inexact argument's numerator and denominator are those
;;; of its exact value, made inexact.
;;; On <rational> and <float>, as in the compiled library (Bugs10 B19).
(defun rational-and-float-generic-fn (name function)
  (let ((generic-function
          (dylan%generic-fn name (make-param-list `((real ,<rational>)) nil nil nil) function)))
    (add-method generic-function
                (dylan%function->method (make-param-list `((real ,<float>)) nil nil nil)
                                        function))
    generic-function))

(defparameter dylan/denominator
  (rational-and-float-generic-fn 'denominator
                                 (lambda (real)
                                   (if (floatp real)
                                       (float (denominator (rational real)) real)
                                       (denominator real)))))
(defparameter dylan/numerator
  (rational-and-float-generic-fn 'numerator
                                 (lambda (real)
                                   (if (floatp real)
                                       (float (numerator (rational real)) real)
                                       (numerator real)))))

(defparameter dylan/angle
  (real-generic-fn 'angle 1 (host-numbers-1 'angle (inexact-function #'phase))))
(defparameter dylan/magnitude
  (real-generic-fn 'magnitude 1 (host-numbers-1 'magnitude #'complex-magnitude)))
;;; There are no complex numbers: the imaginary part of a real is the
;;; integer 0, whatever the real's format, as the compiled library has it.
(defparameter dylan/imag-part
  (real-generic-fn 'imag-part 1
                    (host-numbers-1 'imag-part (lambda (x) (declare (ignore x)) 0))))
(defparameter dylan/real-part
  (real-generic-fn 'real-part 1 (host-numbers-1 'real-part #'realpart)))
(defparameter dylan/rationalize
  (real-generic-fn 'rationalize 1 (host-numbers-1 'rationalize #'rationalize)))

(defparameter dylan/init-function
  (dylan%generic-fn 'init-function any-slot
                    (lambda (slot) (or-false (slot.init-function slot)))))

(defparameter dylan/init-keyword
  (dylan%generic-fn 'init-keyword any-slot
                    ;; Chapter 6: required-init-keyword: is "like
                    ;; init-keyword:", so it is the slot's init-keyword too.
                    (lambda (slot) (or-false (or (slot.init-keyword slot)
                                                 (slot.required-init-keyword slot))))))

(defparameter dylan/init-value (dylan%generic-fn 'init-value any-slot nil))

(add-method
 dylan/init-value
 (dylan%dylan-callable->method
  any-slot
  (lambda (multiple-values next-method slot)
    (declare (ignore next-method))
    (unless (slot? slot)
      (dylan-call dylan/error "not a slot descriptor: ~s" slot))
    (if (slot.has-initial-value? slot)
        (dylan-mv-call dylan/values multiple-values (slot.init-value slot) t)
        (dylan-mv-call dylan/values multiple-values dylan%false dylan%false)))))

(defun method-takes-count? (method count)
  "May METHOD be called with COUNT arguments, as far as their number goes?"
  (and (>= count (method.nrequired method))
       (or (= count (method.nrequired method))
           (method.rest? method)
           (method.keys method))))

(defparameter dylan/applicable-method?
  (dylan%generic-fn
   'applicable-method?
   (make-param-list `((fn ,<object>)) nil t nil)
   (lambda (fn &rest args)
     (unless (functionp fn)
       (dylan-call dylan/error "not a function: ~s" fn))
     ;; METHOD-APPLICABLE? answers a list of specificities; Dylan wants #t.
     ;; Too few sample arguments make a method inapplicable, not an error;
     ;; and so do too many for a method with neither #rest nor #key.
     (flet ((applicable? (method)
              (and (method-takes-count? method (length args))
                   (method-applicable? method args))))
       (bool (if (dylan%generic-function? fn)
                 (any? #'applicable? (generic-function.methods fn))
                 (applicable? fn)))))))

;;; Chapter 8: apply is a function, not a generic function.
(defparameter dylan/apply
 (dylan%dylan-callable->method
  (make-param-list `((fn ,<function>)) nil t nil)
  (lambda (multiple-values next-method fn &rest args)
    (declare (ignore next-method))
    ;; Chapter 8: the last argument, a sequence, is required.  The
    ;; arguments are checked in the compiled library's order: their
    ;; number, the sequence, then the function.
    (when (null args)
      (dylan-call dylan/error "wrong number of arguments (1)"))
    (let ((arguments
            (split-last
             args
             (lambda (early end)
               (let ((sequence (car end)))
                 (unless (true? (library-instance? sequence <sequence>))
                   (dylan-call dylan/error
                               "apply: the last argument is not a sequence: ~s"
                               sequence))
                 ;; Its elements are as <list> answers them, as in the
                 ;; compiled library: an unbounded range has no end, nor
                 ;; a circular list, which apply walks itself -- its own
                 ;; pairs, not by a program's current-element method.
                 (if (consp sequence)
                     (check-range-bounded "apply" sequence)
                     (check-as-bounded sequence))
                 (append early
                         (cond ((listp sequence)
                                (loop for tail = sequence then (list-rest (cdr tail))
                                      while tail
                                      collect (car tail)))
                               ;; A simple object vector's own elements, as
                               ;; in the compiled library (Bugs08 B5)
                               ((simple-vector-p sequence) (coerce sequence 'list))
                               (t (iterate->list #'identity sequence)))))))))
      (unless (functionp fn)
        (dylan-call dylan/error "not a function: ~s" fn))
      (dylan-full-apply fn multiple-values next-method/not-generic arguments)))))

(defparameter dylan/as
  (dylan%generic-fn
   'as
   (make-param-list `((class ,<class>) (object ,<object>)) nil nil nil)
   (lambda (class obj)
     (if (true? (library-instance? obj class))
         obj
         (dylan-call dylan/error "as: ~s cannot be converted to ~s"
                     obj class)))))

(labels ((unwrap (object)
           ;; An <extended-float> as the double-float it holds
           (if (extended-float? object) (extended-float-value object) object))
         ;; Each is given a real: <real> and its subclasses are sealed
         (->exact (class object)
           (declare (ignore class))
           (inexact->exact (unwrap object)))
         (->integer (class object)
           (let ((exact (->exact class object)))
             (if (integerp exact)
                 exact
                 (dylan-call dylan/error "as: ~s cannot be converted to ~s"
                             object class))))
         (->ratio (class object)
           (let ((exact (->exact class object)))
             (if (integerp exact)
                 (dylan-call dylan/error "as: ~s cannot be converted to ~s"
                             object class)
                 exact)))
         (->float-of (format)
           (lambda (class object)
             (declare (ignore class))
             (cond ((not (eq format 'extended)) (coerce (unwrap object) format))
                   ((extended-float? object) object)
                   (t (make-extended-float (coerce object 'double-float))))))
         (->inexact (class object)
           (declare (ignore class))
           ;; Chapter 11: the result is an instance of the class
           (if (extended-float? object) object (exact->inexact object))))
  ;; integer <-> character
  (add-method dylan/as
              (dylan%function->method
               (make-param-list `((class ,(dylan%make-singleton <integer>))
                                  (object ,<character>)) nil nil nil)
               (lambda (class object) (declare (ignore class)) (char-code object))))
  (add-method dylan/as
              (dylan%function->method
               (make-param-list `((class ,(dylan%make-singleton <character>))
                                  (object ,<integer>)) nil nil nil)
               (lambda (class object)
                 (declare (ignore class))
                 (if (<= 0 object #x10FFFF)
                     (code-char object)
                     (dylan-call dylan/error "not a character code: ~s" object)))))
  ;; Number conversions, on the classes the compiled library's are on
  ;; (Bugs10 B1): to a float of any real, to an exact number of a float.
  ;; A number already of the class is the method on <object>'s.
  (add-method dylan/as
              (dylan%function->method
               (make-param-list `((class ,(dylan%make-singleton <rational>))
                                  (object ,<float>)) nil nil nil)
               #'->exact))
  (add-method dylan/as
              (dylan%function->method
               (make-param-list `((class ,(dylan%make-singleton <float>))
                                  (object ,<real>)) nil nil nil)
               #'->inexact))
  (add-method dylan/as
              (dylan%function->method
               (make-param-list `((class ,(dylan%make-singleton <integer>))
                                  (object ,<float>)) nil nil nil)
               #'->integer))
  (add-method dylan/as
              (dylan%function->method
               (make-param-list `((class ,(dylan%make-singleton <ratio>))
                                  (object ,<float>)) nil nil nil)
               #'->ratio))
  (add-method dylan/as
              (dylan%function->method
               (make-param-list `((class ,(dylan%make-singleton <single-float>))
                                  (object ,<real>)) nil nil nil)
               (->float-of 'single-float)))
  (add-method dylan/as
              (dylan%function->method
               (make-param-list `((class ,(dylan%make-singleton <double-float>))
                                  (object ,<real>)) nil nil nil)
               (->float-of 'double-float)))
  (add-method dylan/as
              (dylan%function->method
               (make-param-list `((class ,(dylan%make-singleton <extended-float>))
                                  (object ,<real>)) nil nil nil)
               (->float-of 'extended)))
  ;; symbols, strings, and keywords
  (add-method dylan/as
              (dylan%function->method
               (make-param-list `((class ,(dylan%make-singleton <string>))
                                  (symbol ,<symbol>)) nil nil nil)
               (lambda (class symbol)
                 (declare (ignore class))
                 (check-symbol-representation symbol)
                 ;; A copy: changing it must not rename the symbol.
                 (new-dylan-string (dylan-symbol->string symbol)))))
  (add-method dylan/as
              (dylan%function->method
               (make-param-list `((class ,(dylan%make-singleton <string>))
                                  (keyword ,<keyword>)) nil nil nil)
               (lambda (class keyword)
                 (declare (ignore class))
                 (check-symbol-representation keyword)
                 ;; A Dylan keyword is a Common Lisp keyword here, so
                 ;; unlike the Scheme there is no trailing colon to strip.
                 (new-dylan-string (dylan-symbol->string keyword)))))
  ;; A <byte-string> of a name, which must be of 8-bit characters.
  (dolist (class (list <symbol> <keyword>))
    (add-method dylan/as
                (dylan%function->method
                 (make-param-list `((class ,(dylan%make-singleton <byte-string>))
                                    (name ,class)) nil nil nil)
                 (lambda (class name)
                   (declare (ignore class))
                   (check-symbol-representation name)
                   (library-as <byte-string>
                               (new-dylan-string (dylan-symbol->string name)))))))
  (add-method dylan/as
              (dylan%function->method
               (make-param-list `((class ,(dylan%make-singleton <symbol>))
                                  (string ,<string>)) nil nil nil)
               (lambda (class string)
                 (declare (ignore class))
                 ;; A program's string by its characters (Bugs10 B4)
                 (setf string (string-text string))
                 (remember-spelling
                  (dylan-user-symbol (canonicalize-string-for-symbol string))
                  (copy-seq string)))))
  (add-method dylan/as
              (dylan%function->method
               (make-param-list `((class ,(dylan%make-singleton <keyword>))
                                  (string ,<string>)) nil nil nil)
               (lambda (class string)
                 (declare (ignore class))
                 (setf string (string-text string))
                 (remember-spelling
                  (intern (canonicalize-string-for-symbol string) :keyword)
                  (copy-seq string))))))

(defparameter dylan/complement
  (dylan%function->method
   one-function
   (lambda (fn)
     (rest-method (lambda (multiple-values next-method &rest args)
                    (declare (ignore multiple-values next-method))
                    (bool (false? (dylan-apply fn args))))))))

(defparameter dylan/compose
  (dylan%function->method
   at-least-one-function
   (lambda (fn &rest rest-fns)
     (if (null rest-fns)
         fn
         (rest-method
          (lambda (multiple-values next-method &rest args)
            (declare (ignore next-method))
            (labels ((compose (fn rest-fns)
                       (dylan%check-runtime-stack)
                       (if (null rest-fns)
                           (dylan-apply fn args)
                           (dylan-call fn (compose (car rest-fns)
                                                   (cdr rest-fns))))))
              (dylan-mv-call fn multiple-values
                             (compose (car rest-fns) (cdr rest-fns))))))))))

(defparameter dylan/disjoin
  (dylan%function->method
   at-least-one-function
   ;; A new function, even of one predicate, as the compiled library makes;
   ;; the last predicate's values are all answered.
   (lambda (fn &rest rest-fns)
     (rest-method (lambda (multiple-values next-method &rest args)
       (declare (ignore next-method))
       (loop with current = fn
             with remaining = rest-fns
             do (if (null remaining)
                    (return (dylan-mv-apply current multiple-values args))
                    (let ((value (dylan-apply current args)))
                      (if (true? value)
                          (return value)
                          (progn (setf current (car remaining))
                                 (pop remaining)))))))))))

(defparameter dylan/conjoin
  (dylan%function->method
   at-least-one-function
   ;; A new function, even of one predicate, as the compiled library makes;
   ;; the last predicate's values are all answered.
   (lambda (fn &rest rest-fns)
     (rest-method (lambda (multiple-values next-method &rest args)
       (declare (ignore next-method))
       (loop with current = fn
             with remaining = rest-fns
             do (if (null remaining)
                    (return (dylan-mv-apply current multiple-values args))
                    (if (true? (dylan-apply current args))
                        (progn (setf current (car remaining))
                               (pop remaining))
                        (return dylan%false)))))))))

(defparameter dylan/curry
  (dylan%function->method
   function-and-arguments
   (lambda (fn &rest curried-args)
     (rest-method (lambda (multiple-values next-method &rest args)
       (declare (ignore next-method))
       (dylan-mv-apply fn multiple-values (append curried-args args)))))))

(defparameter dylan/rcurry
  (dylan%function->method
   function-and-arguments
   (lambda (fn &rest curried-args)
     (rest-method (lambda (multiple-values next-method &rest args)
       (declare (ignore next-method))
       (dylan-mv-apply fn multiple-values (append args curried-args)))))))
