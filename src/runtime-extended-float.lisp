;;;; Copyright 2026 Blake McBride.  See ../LICENSE.
;;;;
;;;; <extended-float> arithmetic (chapter 14).
;;;;
;;;; An <extended-float> is a double-float in a structure of its own
;;;; (EXTENDED-FLOAT in compat.lisp), as in the compiler to C it is a C
;;;; double with a class of its own.  It has no methods of its own: the
;;;; library's methods of each numeric generic function take it, on the
;;;; classes the compiled library's are on (<number>, <real>, ...), so that
;;;; a program's method on <float> or <real> applies to it alike (Bugs10
;;;; B19).  Each of those methods is replaced here by one that calls it on
;;;; the double-floats such arguments hold and makes a float result an
;;;; <extended-float>: the widest format, so that is the floating-point
;;;; contagion of Common Lisp the chapter adopts.  binary< and =hash take
;;;; one in their own methods (Bugs10 B1).

(in-package #:dylan)

(defun extended-result (value)
  "VALUE, a float made an <extended-float>."
  (if (floatp value) (make-extended-float (coerce value 'double-float)) value))

(defun host-argument (x)
  "X, or the double-float it holds if it is an <extended-float>."
  (if (extended-float? x) (extended-float-value x) x))

(defun extended-call (method multiple-values next-method arguments)
  "METHOD, a library method, called on ARGUMENTS, some of them
<extended-float>s, as on the double-floats they hold, with a float result
made an <extended-float>."
  (let ((result (let ((*extended-float-arguments* arguments))
                  (apply method multiple-values next-method
                         (mapcar #'host-argument arguments)))))
    (if (and multiple-values (eq result multiple-values))
        ;; Every value: the vector holds the first ones and, in its last
        ;; element, the list of the rest (DYLAN/VALUES).
        (let ((last (1- (length multiple-values))))
          (dotimes (i last)
            (setf (aref multiple-values i) (extended-result (aref multiple-values i))))
          (setf (aref multiple-values last)
                (mapcar #'extended-result (aref multiple-values last)))
          multiple-values)
        (extended-result result))))

(defun extended-float-method (method nrequired)
  "The function of METHOD, a library method with NREQUIRED required
arguments and no others when NREQUIRED is 1 or 2, made to take
<extended-float> arguments."
  (case nrequired
    ((1) (lambda (multiple-values next-method a)
           (if (extended-float? a)
               (extended-call method multiple-values next-method (list a))
               (funcall method multiple-values next-method a))))
    ((2) (lambda (multiple-values next-method a b)
           (if (or (extended-float? a) (extended-float? b))
               (extended-call method multiple-values next-method (list a b))
               (funcall method multiple-values next-method a b))))
    (t (lambda (multiple-values next-method &rest arguments)
         (if (some #'extended-float? arguments)
             (extended-call method multiple-values next-method arguments)
             (apply method multiple-values next-method arguments))))))

(dolist (generic-function
         (list dylan/binary+ dylan/binary- dylan/binary* dylan/binary/
               dylan/unary- dylan/unary/ dylan/binary=
               dylan/abs dylan/sin dylan/cos dylan/tan dylan/asin dylan/acos
               dylan/atan dylan/atan2 dylan/sinh dylan/cosh dylan/tanh
               dylan/asinh dylan/acosh dylan/atanh dylan/exp dylan/log
               dylan/expt dylan/sqrt dylan/modulo dylan/remainder
               dylan/floor dylan/ceiling dylan/truncate dylan/round
               dylan/floor/ dylan/ceiling/ dylan/truncate/ dylan/round/
               dylan/numerator dylan/denominator dylan/rationalize
               dylan/zero? dylan/positive? dylan/negative? dylan/integral?
               dylan/magnitude dylan/angle
               dylan/real-part dylan/imag-part
               dylan/make-rectangular dylan/make-polar))
  (let* ((data (generic-function-data generic-function))
         (nrequired (if (or (generic-function-data.rest? data)
                            (generic-function-data.keys data))
                        nil
                        (generic-function-data.nrequired data))))
    (dolist (method (copy-list (generic-function-data.methods data)))
      ;; Those an <extended-float> may be passed to
      (when (some (lambda (specializer)
                    (and (not (singleton? specializer))
                         (subclass? <extended-float> specializer)))
                  (method.specializers method))
        (add-method generic-function
                    (dylan%dylan-callable->method
                     (method.param-list method)
                     (extended-float-method method nrequired)))))))
