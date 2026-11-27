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
;;;; Miscellaneous Dylan Functions
;;;;                               (was Thomas's src/runtime-functions.scm)

(in-package #:dylan)

;;;
;;; Specialized MAKE for some built in classes
;;;

(add-method
 dylan/make
 (dylan%function->method
  (make-param-list `((class ,(dylan%make-singleton <generic-function>)))
                   nil nil '(:debug-name :required :rest? :key?))
  (lambda (class &rest rest)
    (let ((name (dylan%find-keyword rest :debug-name
                                    (lambda () nil)))
          (nrequired
            (dylan%find-keyword
             rest :required
             (lambda ()
               (dylan-call dylan/error
                           "make: a <generic-function> needs required:, an integer not below 0"))))
          (rest? (true? (dylan%find-keyword rest :rest?
                                            (lambda () dylan%false))))
          (keys (let ((keys (dylan%find-keyword rest :key?
                                                (lambda () dylan%false))))
                  (and (true? keys) (or keys t)))))
      (unless (and (integerp nrequired) (>= nrequired 0))
        (dylan-call dylan/error
                    "make: a <generic-function> needs required:, an integer not below 0"))
      (when (and name (not (false? name)) (not (symbolp name)))
        (dylan-call dylan/error "make: debug-name: must be a symbol: ~s" name))
      (dylan%create-generic-function name nrequired keys rest?)))))

;;; Chapter 11: classes can be made with MAKE as well as DEFINE-CLASS.
;;; superclasses: is a class or a sequence of them (default <object>);
;;; slots are added afterwards with ADD-SLOT.
(add-method
 dylan/make
 (dylan%function->method
  (make-param-list `((class ,(dylan%make-singleton <class>)))
                   nil nil '(:superclasses :debug-name))
  (lambda (class &rest rest)
    (validate-keywords rest '(:superclasses :debug-name)
                       (lambda (&rest args) (dylan-apply dylan/error args)))
    (let ((superclasses (dylan%find-keyword rest :superclasses
                                            (lambda () <object>)))
          (name (dylan%find-keyword rest :debug-name
                                    (lambda () '|anonymous class|))))
      (declare (ignore class))
      ;; As make of a <generic-function> says: a name that is no symbol
      ;; could not be printed
      (cond ((false? name) (setf name '|anonymous class|))
            ((not (symbolp name))
             (dylan-call dylan/error "make: debug-name: must be a symbol: ~s" name)))
      (dylan%make-a-class name
                          (if (class? superclasses)
                              (list superclasses)
                              (iterate->list #'identity superclasses))
                          '()
                          "make")))))

(add-method
 dylan/make
 (dylan%function->method
  (make-param-list `((class ,(dylan%make-singleton <singleton>)))
                   nil nil '(:object))
  (lambda (class &rest rest)
    (let ((object (dylan%find-keyword
                   rest :object
                   (lambda ()
                     (dylan-call dylan/error
                                 "make: a <singleton> needs object:")))))
      (dylan%make-singleton object)))))

(add-method
 dylan/make
 (dylan%function->method
  (make-param-list `((class ,(dylan%make-singleton <complex>)))
                   nil nil '(:real :imag :magnitude :angle))
  (lambda (class &rest rest)
    ;; Chapter 14: "No other init-keyword combination is legal."
    (validate-keywords rest '(:real :imag :magnitude :angle) #'keyword-error)
    (let ((real (dylan%find-keyword rest :real (lambda () nil)))
          (imag (dylan%find-keyword rest :imag (lambda () nil)))
          (mag (dylan%find-keyword rest :magnitude (lambda () nil)))
          (angle (dylan%find-keyword rest :angle (lambda () nil))))
      (cond ((and (not real) (not imag) (not mag) (not angle))
             (dylan-call dylan/make-rectangular 0 0))
            ((and real (not imag) (not mag) (not angle))
             (dylan-call dylan/make-rectangular real 0))
            ((and (not real) imag (not mag) (not angle))
             (dylan-call dylan/make-rectangular 0 imag))
            ((and real imag (not mag) (not angle))
             (dylan-call dylan/make-rectangular real imag))
            ((and (not real) (not imag) mag (not angle))
             (dylan-call dylan/make-polar mag 0))
            ((and (not real) (not imag) (not mag) angle)
             (dylan-call dylan/make-polar 0 angle))
            ((and (not real) (not imag) mag angle)
             (dylan-call dylan/make-polar mag angle))
            (t (dylan-call dylan/error
                           "make: an invalid combination of init-keywords for <complex>")))))))

;;;
;;; Misc Generic Functions
;;;

(defun check-generic-function (object)
  (unless (dylan%generic-function? object)
    (dylan-call dylan/error "not a generic function: ~s" object)))

;;; The generic functions of chapter 10 below have one method, on
;;; <object>, which checks its arguments, as in compiled programs.

(defparameter dylan/find-method
  (dylan%generic-fn 'find-method two-objects
                    ;; Chapter 10: #f for a list of the wrong length too,
                    ;; which no method of the generic function has.
                    (lambda (generic-function specializers)
                      (check-generic-function generic-function)
                      (unless (listp specializers)
                        (dylan-call dylan/error "not a list: ~s" specializers))
                      ;; A circular list is the specializers of no method;
                      ;; an improper one is a <type-error> of its tail
                      ;; (design note 16), as size gives it.
                      (let ((length (dylan-list-length specializers)))
                        (cond ((= length -1) dylan%false)
                              ((cdr (cl:last specializers))
                               (improper-list-tail (cdr (cl:last specializers))))
                              (t (or-false
                                  (and (= length (generic-function.nrequired generic-function))
                                       (find-method generic-function specializers)))))))))

(defparameter dylan/generic-function-methods
  (dylan%generic-fn 'generic-function-methods one-object
                    ;; Kept newest first; answered in definition order.
                    (lambda (generic-function)
                      (check-generic-function generic-function)
                      (reverse (generic-function.methods generic-function)))))

;;; The hyperbolic functions are Common Lisp's (chapter 14), with exact
;;; arguments made double-floats as for the others in runtime-methods.lisp.

(defparameter dylan/acosh
  (dylan%generic-fn 'acosh one-number
                    (real-domain-function #'acosh (lambda (x) (< x 1))
                                          "acosh: the result would be complex: ~s")))
(defparameter dylan/asinh
  (dylan%generic-fn 'asinh one-number (inexact-function #'asinh)))
(defparameter dylan/atanh
  (dylan%generic-fn 'atanh one-number
                    (real-domain-function #'atanh (lambda (x) (>= (abs x) 1))
                                          "atanh: the argument is out of range: ~s")))
(defparameter dylan/cosh
  (dylan%generic-fn 'cosh one-number (inexact-function #'cosh)))
(defparameter dylan/sinh
  (dylan%generic-fn 'sinh one-number (inexact-function #'sinh)))
(defparameter dylan/tanh
  (dylan%generic-fn 'tanh one-number (inexact-function #'tanh)))

(defparameter dylan/add-slot
  (dylan%generic-fn 'add-slot
                    (make-param-list `((slot-owner ,<object>))
                                     nil nil
                                     '(:getter :setter :type :init-value
                                       :init-function :init-keyword
                                       :required-init-keyword :debug-name
                                       :allocation))
                    #'add-slot))

(defparameter dylan/freeze-methods
  (dylan%generic-fn 'freeze-methods
                    (make-param-list `((generic-function ,<generic-function>))
                                     nil t nil)
                    (lambda (generic-function &rest specializers)
                      (unless (= (length specializers)
                                 (generic-function.nrequired generic-function))
                        (dylan-call dylan/error
                                    "freeze-methods -- one specializer per required argument"
                                    generic-function specializers))
                      (dolist (specializer specializers)
                        (unless (or (class? specializer)
                                    (singleton? specializer))
                          (dylan-call dylan/error
                                      "freeze-methods -- not a class or singleton"
                                      specializer)))
                      (push specializers
                            (generic-function-data.frozen
                             (generic-function-data generic-function)))
                      generic-function)))

(defparameter dylan/function-arguments
  (dylan%generic-fn 'function-arguments one-object
                    (lambda (object)
                      (dylan-call dylan/error "function-arguments: not a function: ~s"
                                  object))))

(defun keyword-sequence (keys)
  "Chapter 10: function-arguments' third value -- #f without #key, else the
keywords, a sequence that may be empty.  :ANY, with which the runtime's
own functions such as make take any keyword arguments, is #rest without
#key in Dylan's terms: #f."
  (cond ((or (null keys) (eq keys :any)) dylan%false)
        ((consp keys) keys)
        (t '())))

(progn
  (add-method
   dylan/function-arguments
   (dylan%dylan-callable->method
    (make-param-list `((method ,<method>)) nil nil nil)
    (lambda (multiple-values next-method method)
      (unless (functionp method)          ; a program's subclass's instance
        (dylan-call dylan/error "function-arguments: not a function: ~s" method))
      (dylan-full-call dylan/values multiple-values next-method
                       (method.nrequired method)
                       (bool (or (method.rest? method) (eq (method.keys method) :any)))
                       (keyword-sequence (method.keys method))))))
  (add-method
   dylan/function-arguments
   (dylan%dylan-callable->method
    (make-param-list `((generic-function ,<generic-function>)) nil nil nil)
    (lambda (multiple-values next-method generic-function)
      (unless (functionp generic-function)
        (dylan-call dylan/error "function-arguments: not a function: ~s" generic-function))
      (dylan-full-call dylan/values multiple-values next-method
                       (generic-function.nrequired generic-function)
                       (bool (or (generic-function.rest? generic-function)
                                 (eq (generic-function.keys generic-function) :any)))
                       (keyword-sequence (generic-function.keys generic-function)))))))

(defparameter dylan/make-polar
  (dylan%generic-fn 'make-polar two-reals
                    (lambda (magnitude angle)
                      (if (eql angle 0)
                          magnitude
                          (let ((m (->inexact-argument magnitude))
                                (a (->inexact-argument angle)))
                            (complex (* m (cos a)) (* m (sin a))))))))

(defparameter dylan/make-rectangular
  (dylan%generic-fn 'make-rectangular two-reals
                    ;; An exact zero imaginary part gives a real; an
                    ;; inexact one is kept, and makes the result inexact.
                    (lambda (real imaginary)
                      (if (eql imaginary 0)
                          real
                          (complex real imaginary)))))

(defparameter dylan/method-specializers
  (dylan%generic-fn 'method-specializers one-object
                    (lambda (method)
                      (unless (and (functionp method)
                                   (not (dylan%generic-function? method)))
                        (dylan-call dylan/error "not a method: ~s" method))
                      (method.specializers method))))

;;; Chapter 10: singleton is a function, not a generic function.
(defparameter dylan/singleton
  (dylan%function->method one-object #'dylan%make-singleton))

(defparameter dylan/sorted-applicable-methods
  (dylan%generic-fn 'sorted-applicable-methods
                    (make-param-list `((generic-function ,<object>)) nil t nil)
                    ;; With too few sample arguments no method applies.
                    (lambda (generic-function &rest args)
                      (check-generic-function generic-function)
                      (if (< (length args)
                             (generic-function.nrequired generic-function))
                          '()
                          (sorted-applicable-methods
                           (generic-function.methods generic-function)
                           args)))))

(defparameter dylan/remove-method
  (dylan%generic-fn
   'remove-method
   (make-param-list `((generic-function ,<generic-function>)
                      (method ,<method>))
                    nil nil nil)
   (lambda (generic-function method)
     (when (generic-function.read-only? generic-function)
       (dylan-call dylan/error
                   "remove-method -- generic function is read-only"
                   generic-function method))
     (delete-method! generic-function method))))

(defparameter dylan/slot-descriptor
  ;; I'm ignoring the problem of making singletons of Lisp-native immutable
  ;; objects, and adding slots to the singleton.
  (dylan%generic-fn
   'slot-descriptor
   ;; Any getter: one that reads no slot of the instance gives #f (chapter 11)
   (make-param-list `((instance ,<object>) (getter ,<object>))
                    nil nil nil)
   (lambda (obj getter)
     (let ((slot (or (object-singleton-slot obj getter)
                     (same-slot-getter-in-slot-vector->slot
                      getter (class.slots (get-type obj))))))
       (if slot (slot-original slot) dylan%false)))))

(defun singleton-slot-values (instance slot-desc)
  "The extra-slot-values vector holding SLOT-DESC, when it is a slot added
to INSTANCE's singleton rather than one of its class's slots."
  (dolist (singleton (object-singletons instance) nil)
    (when (find slot-desc (singleton.extra-slot-descriptors singleton))
      (return (singleton.extra-slot-values singleton)))))

(defun instance-slot-descriptor (instance slot-desc)
  "SLOT-DESC as INSTANCE's class has it.  Each class keeps its own copy of
an inherited slot's descriptor, saying where that class stores the slot,
which multiple inheritance can make another place than the superclass's;
a descriptor of a class INSTANCE is not an instance of is an error."
  (flet ((find-in (class)
           (find slot-desc (class.slots class)
                 :key (lambda (slot) (and slot (slot-original slot))))))
    (let ((class (get-type instance)))
      (cond ((find-in class))
            ((and (class? class)
                  (some #'find-in (class-precedence-list class)))
             (same-slot-getter-in-slot-vector->slot (slot.getter slot-desc)
                                                    (class.slots class)))
            (t (dylan-call dylan/error "slot-value: the object does not have the slot: ~s"
                           instance))))))

(defparameter dylan/slot-value
  (dylan%generic-fn
   'slot-value
   (make-param-list `((instance ,<object>) (slot-desc ,<object>))
                    nil nil nil)
   (lambda (instance slot-desc)
     (unless (slot? slot-desc)
       (dylan-call dylan/error "not a slot descriptor: ~s" slot-desc))
     (unless (singleton-slot-values instance slot-desc)
       (setf slot-desc (instance-slot-descriptor instance slot-desc)))
     (let ((allocation (slot.allocation slot-desc))
           (loc (slot.data-location slot-desc)))
       ;; The Scheme applied VECTOR-REF straight to the instance and to the
       ;; class, which worked only because MIT Scheme records were vectors;
       ;; the data vectors are what was meant.
       (let ((value
               (case allocation
                 ((instance)
                  (let ((values (or (singleton-slot-values instance slot-desc)
                                    (and (instance? instance) (instance.data instance)))))
                    (if values
                        (aref values loc)
                        ;; Not an instance: a slot define-slot gave its
                        ;; built-in class
                        (cdr (native-slot-cell instance (slot.getter slot-desc) t)))))
                 ((class) (aref (class.class-data (car loc)) (cdr loc)))
                 ((each-subclass)
                  (aref (class.class-data (get-type instance)) loc))
                 ;; Chapter 11: an error for a virtual slot.
                 ((virtual)
                  (dylan-call dylan/error "slot-value: a virtual slot has no storage: ~s"
                              slot-desc))
                 ((constant) loc)
                 (t (dylan-call dylan/error "slot-value -- internal error"
                                slot-desc allocation)))))
         ;; Chapter 6: getting an uninitialized slot is an error.
         (if (eq value *the-uninitialized-slot-value*)
             ;; As a compiled program words it
             (dylan-call dylan/error
                         "slot-value: the slot is not initialized: ~s"
                         instance)
             value))))))

(defparameter dylan/setter/slot-value/
  (dylan%generic-fn
   'setter/slot-value/
   (make-param-list `((instance ,<object>) (slot-desc ,<object>)
                      (new-value ,<object>))
                    nil nil nil)
   (lambda (instance slot-desc new-value)
     ;; As slot-value says it, and a compiled program
     (unless (slot? slot-desc)
       (dylan-call dylan/error "not a slot descriptor: ~s" slot-desc))
     (unless (singleton-slot-values instance slot-desc)
       (setf slot-desc (instance-slot-descriptor instance slot-desc)))
     (unless (match-specializer? new-value (slot.type slot-desc))
       (dylan-call dylan/error
                   (dylan-call dylan/make <type-error>
                               :value new-value :type (slot.type slot-desc))))
     (let ((allocation (slot.allocation slot-desc))
           (loc (slot.data-location slot-desc)))
       (case allocation
         ((instance)
          (let ((values (or (singleton-slot-values instance slot-desc)
                            (and (instance? instance) (instance.data instance)))))
            (if values
                (setf (aref values loc) new-value)
                (setf (cdr (native-slot-cell instance (slot.getter slot-desc) nil))
                      new-value))))
         ((class)
          (setf (aref (class.class-data (car loc)) (cdr loc)) new-value))
         ((each-subclass)
          (setf (aref (class.class-data (get-type instance)) loc) new-value))
         ((virtual)
          (dylan-call dylan/error "slot-value: a virtual slot has no storage: ~s"
                      slot-desc))
         ((constant)
          (dylan-call dylan/error "slot-value: a constant slot cannot be set: ~s"
                      instance))
         (t (dylan-call dylan/error
                        "(setter slot-value) -- internal error"
                        slot-desc allocation)))))))

(defparameter dylan/make-read-only
  (dylan%generic-fn 'make-read-only one-class
                    (lambda (class)
                      (setf (class.read-only? class) t)
                      class)))

(add-method
 dylan/make-read-only
 (dylan%function->method
  (make-param-list `((generic-function ,<generic-function>)) nil nil nil)
  (lambda (generic-function)
    (set-generic-function.read-only?! generic-function t)
    generic-function)))

(defparameter dylan/seal
  (dylan%generic-fn 'seal one-class
                    ;; Sealing also makes the class read-only (chapter 11).
                    (lambda (class)
                      (setf (class.sealed? class) t)
                      (setf (class.read-only? class) t)
                      class)))

(defparameter dylan/remove-slot
  (dylan%generic-fn 'remove-slot
                    (make-param-list `((slot-owner ,<object>)
                                       (slot-descriptor ,<slot-descriptor>))
                                     nil nil nil)
                    #'dylan%remove-slot))

