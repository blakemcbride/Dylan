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
;;;; More of the compiler: exception handler special forms
;;;;
;;;; HANDLER-BIND, HANDLER-CASE               (was Thomas's src/comp-exc.scm)

(in-package #:dylan)

(defun handler-test-and-description (keywords)
  "The test and description forms of a handler's KEYWORDS, or their
defaults."
  (values (dylan%find-keyword keywords :test
                              (lambda () '(method (condition) condition t)))
          ;; Chapter 13: #f when the handler supplies none.
          (dylan%find-keyword keywords :description (lambda () dylan%false))))

(defun compile-handler-bind-form (e module-vars bound-vars really-compile
                                  multiple-values? continue)
  (must-have-syntax e 1 "handler-bind")
  (let ((handler-spec (car e))
        (form (if (null (cdr e)) dylan%false `(begin ,@(cdr e)))))
    (must-have-syntax handler-spec 2 "handler-bind handler")
    (let ((keywords (cddr handler-spec)))
      (check-keyword-options keywords '(:test :description) "handler-bind")
      (multiple-value-bind (test desc) (handler-test-and-description keywords)
        ;; In the order they are written, as the compiler to C expands
        ;; their macros (Bugs10 B15); the body is a reduction
        (compile-forms
         (list (car handler-spec) (cadr handler-spec) test desc form)
         module-vars bound-vars really-compile multiple-values?
         (lambda (codes module-vars)
           (destructuring-bind (type func test desc form) codes
             (funcall continue
                      `(dylan%handler-bind ,type ,func ,test ,desc (lambda () ,form))
                      module-vars))))))))

(defun compile-handler-case-form (e module-vars bound-vars really-compile
                                  multiple-values? continue)
  (must-have-syntax e 1 "handler-case")
  (let ((protected-form (car e))
        (protections (cdr e)))
    (dolist (protection protections)
      (unless (and (list-of-at-least-length? protection 1)
                   (list-of-at-least-length? (car protection) 1))
        (syntax-error "handler-case" "bad clause ~a" protection))
      ;; Chapter 13: a clause's options are condition:, a variable, and
      ;; test: and description:, as for handler-bind.
      (let ((options (cdr (car protection))))
        (check-keyword-options options '(:condition :test :description) "handler-case")
        (loop for (key value) on options by #'cddr
              do (when (and (eq key :condition) (not (variable-name? value)))
                   (dylan%error "handler-case condition:: ~s is not a variable name"
                                value)))))
    (funcall
     really-compile protected-form module-vars bound-vars multiple-values?
     (lambda (compiled-form module-vars)
       (labels
           ((walk (protections code module-vars)
              (if (null protections)
                  (funcall
                   continue
                   `(funcall (dylan%call/cc
                              (lambda (!handler-case/exit) ,code)))
                   module-vars)
                  (let* ((this-binding (car protections))
                         (protection (car this-binding))
                         (forms (cdr this-binding))
                         (type (car protection))
                         (keywords (cdr protection))
                         (condition (dylan%find-keyword keywords :condition
                                                        (lambda () nil)))
                         (condition (and condition
                                         (variable->lexical condition))))
                    ;; The clause's type, test and description, then its
                    ;; body, as the compiler to C expands their macros
                    ;; (Bugs10 B15)
                    (multiple-value-bind (test desc) (handler-test-and-description keywords)
                      (compile-forms
                       (list type test desc) module-vars bound-vars really-compile nil
                       (lambda (spec module-vars)
                         (funcall
                          really-compile
                          (if forms `(begin ,@forms) dylan%false) module-vars
                          (if condition (cons condition bound-vars) bound-vars)
                          multiple-values?
                          (lambda (compiled-function-body module-vars)
                            (walk (cdr protections)
                                  `(dylan%handler-bind
                                    ,(first spec)
                                    (lambda (!handler-case/multiple-values
                                             !next-method
                                             ,(or condition '!condition)
                                             !next-handler)
                                      (declare (ignorable !handler-case/multiple-values
                                                          !next-method
                                                          ,(or condition '!condition)
                                                          !next-handler))
                                      (funcall !handler-case/exit
                                               (lambda () ,compiled-function-body)))
                                    ,(second spec)
                                    ,(third spec)
                                    (lambda () ,code))
                                  module-vars))))))))))
         (walk protections
               `(let ((!handler-case/value ,compiled-form))
                  (funcall !handler-case/exit
                           (lambda () !handler-case/value)))
               module-vars))))))
