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
;;;; More of the compiler: simple special forms
;;;;
;;;; SET!, COND, CASE, SELECT, FOR       (was Thomas's src/comp-sf.scm)

(in-package #:dylan)

;;; SET!

(defun compile-set!-form (e mod-vars bound-vars compiler
                          multiple-values? continue)
  (unless (list-of-length? e 2)
    (dylan%error "set!: needs a place and a new value"))
  (let ((place (car e))
        (value (cadr e)))
    ;; Chapter 7: a place is a variable or (name argument ...).
    (unless (or (variable-name? place)
                (and (consp place) (symbolp (car place)) (variable-name? (car place))
                     (null (cdr (cl:last place)))))
      (dylan%error "set!: bad place ~a" (printed-form place)))
    (when (variable-name? place)
      (check-not-macro-variable place bound-vars))
    ;; The place's forms before the new value, in the order they are
    ;; written, as the compiler to C expands their macros (Bugs10 B15)
    (funcall
     (if (variable-name? place)
         (lambda (continue) (funcall continue '() mod-vars))
         (lambda (continue)
           (compile-forms `((setter ,(car place)) ,@(cdr place))
                          mod-vars bound-vars compiler nil continue)))
     (lambda (subform-codes mod-vars)
      (funcall
       compiler value mod-vars bound-vars nil
       (lambda (value-code module-vars)
       (cond
         ((variable-name? place)
          (let ((name (variable->name place)))
            (funcall
             continue
             (if (member (name->lexical name) bound-vars)
                 `(let ((!saved-value ,value-code))
                    (setq ,(name->lexical name) !saved-value)
                    !saved-value)
                 `(let ((!saved-value ,value-code))
                    ;; Chapter 7: an error if there is no such variable.
                    (dylan%free-variable-ref ,(name->module-variable name)
                                             ',name)
                    (dylan%check-assignable ',(name->module-variable name)
                                            ',place)
                    (setq ,(name->module-variable name) !saved-value)
                    ;; The fast paths inline the function the variable
                    ;; held, which it holds no longer.
                    ,@(let ((guards (fast-path-guards
                                     (name->module-variable name))))
                        (and guards
                             `((setf ,@(loop for guard in guards
                                             append (list guard nil))))))
                    !saved-value))
             (add-variable name bound-vars module-vars))))
         ((and (listp place) (null (cdr (cl:last place))))
          ;; Chapter 7: the form means ((setter name) arg ... value), so
          ;; the place's arguments are evaluated before the new value,
          ;; left to right (chapter 3).
          (let ((temps (loop for i from 1 to (length (cdr subform-codes))
                             collect (new-name "!set/" (princ-to-string i) "/"))))
            (funcall continue
                     `(let* (,@(mapcar #'list temps (cdr subform-codes))
                             (!saved-value ,value-code))
                        (dylan%call ,multiple-values? ,(car subform-codes)
                                    ,@temps !saved-value)
                        !saved-value)
                     module-vars)))
         (t (dylan%error "set!: bad place ~a" (printed-form place))))))))))

;;; COND

(defun compile-cond-form (clauses module-vars bound-vars compiler
                          multiple-values? continue)
  (labels
      ((compile-clause (clause mod-vars continue)
         (must-have-syntax clause 1 "cond clause")
         (let ((predicate (car clause))
               (consequents (cdr clause)))
           (funcall
            compiler predicate mod-vars bound-vars nil
            (lambda (pred-code mod-vars)
              (if (null consequents)
                  ;; A clause of a test alone answers the test's value.
                  (funcall continue
                           `((true? (setq !cond-value ,pred-code))
                             !cond-value)
                           mod-vars)
                  (compile-forms consequents mod-vars bound-vars
                                 compiler multiple-values?
                                 (lambda (consequent-code mod-vars)
                                   (funcall continue
                                            `((true? ,pred-code)
                                              ,@consequent-code)
                                            mod-vars))))))))
       (compile-remaining-clauses (clauses mod-vars continue)
         (if (null clauses)
             (funcall continue `((t ,compiled-sharp-f)) mod-vars)
             (compile-clause
              (car clauses) mod-vars
              (lambda (this-clause-code mod-vars)
                (compile-remaining-clauses
                 (cdr clauses) mod-vars
                 (lambda (rest-clauses-code mod-vars)
                   (funcall continue
                            (cons this-clause-code rest-clauses-code)
                            mod-vars))))))))
    (must-have-syntax clauses 0 "cond")
    (compile-remaining-clauses clauses module-vars
                               (lambda (clause-code mod-vars)
                                 (funcall continue
                                          `(let ((!cond-value nil))
                                             (declare (ignorable !cond-value))
                                             (cond ,@clause-code))
                                          mod-vars)))))

;;; CASE
;;;
;;; Scheme's CASE compares with EQV? and spells its default clause ELSE.
;;; Common Lisp's CASE would take a clause whose key list is (t) or
;;; (otherwise) to be the default, so the expansion here is a COND over
;;; MEMBER instead, which compares with ID? -- EQL, but for an extended
;;; float, which is the same object as another of its value.

(defun check-case-keys-once (clauses)
  "Chapter 8: it is an error for a key to appear in more than one match
list.  The keys are compared as case compares them, by id?: two string
literals never are, but one string a macro puts in two match lists is."
  (let ((seen '()))
    (dolist (clause clauses)
      (when (and (consp clause) (consp (car clause))
                 (null (cdr (cl:last (car clause)))))
        ;; One match list may repeat a key
        (let ((mine '()))
          (dolist (key (car clause))
            (when (member key seen :test #'id?)
              (syntax-error "case" "~a appears in more than one match list" key))
            (pushnew key mine :test #'id?))
          (setf seen (append mine seen)))))))

(defun compile-case-form (e module-vars bound-vars compiler
                          multiple-values? continue)
  (must-have-syntax e 1 "case")
  (check-case-keys-once (cdr e))
  (let ((have-default? nil))
    (labels
        ((compile-clause (clause mod-vars continue)
           (unless (and (consp clause) (proper-list? clause))
             (syntax-error "case" "bad clause ~a" clause))
           (let ((match-list (car clause))
                 (consequents (cdr clause)))
             (let ((new-match
                     (cond ((or (eq match-list :else) (eq match-list t))
                            (setf have-default? t)
                            t)
                           ((and (listp match-list)
                                 (null (cdr (cl:last match-list))))
                            `(member !case-key ',match-list :test #'id?))
                           (t (dylan%error "case: bad match list ~a" (printed-form match-list))))))
               (if (null consequents)
                   (funcall continue `(,new-match ,compiled-sharp-f) mod-vars)
                   (compile-forms consequents mod-vars bound-vars compiler
                                  multiple-values?
                                  (lambda (consequent-code mod-vars)
                                    (funcall continue
                                             `(,new-match ,@consequent-code)
                                             mod-vars))))))))
      (let ((expr (car e)))
        (funcall
         compiler expr module-vars bound-vars nil
         (lambda (expr-code mod-vars)
           (labels
               ((walk (clauses compiled mod-vars)
                  (if (null clauses)
                      (funcall
                       continue
                       `(let ((!case-key ,expr-code))
                          (cond ,@(reverse compiled)
                                ,@(if have-default?
                                      '()
                                      `((t (dylan-call dylan/error
                                                       "case: no clause matches ~s"
                                                       !case-key))))))
                       mod-vars)
                      (if have-default?
                          (dylan%error "case: the else: clause must be the last")
                          (compile-clause (car clauses) mod-vars
                                          (lambda (code mod-vars)
                                            (walk (cdr clauses)
                                                  (cons code compiled)
                                                  mod-vars)))))))
             (walk (cdr e) '() mod-vars))))))))

;;; SELECT

(defun compile-select-form (e module-vars bound-vars compiler
                            multiple-values? continue)
  (must-have-syntax e 2 "select")
  (let ((have-default? nil))
    (labels
        ((compile-clause (clause mod-vars continue)
           (unless (and (consp clause) (proper-list? clause))
             (syntax-error "select" "bad clause ~a" clause))
           (let ((match-list (car clause))
                 (consequents (cdr clause)))
             (let ((new-match
                     (cond ((or (eq match-list :else) (eq match-list t))
                            (setf have-default? t)
                            t)
                           ((and (listp match-list)
                                 (null (cdr (cl:last match-list))))
                            (compile-forms
                             match-list mod-vars bound-vars compiler nil
                             (lambda (matches new-mod-vars)
                               (setf mod-vars new-mod-vars)
                               `(or ,@(mapcar
                                       (lambda (code)
                                         `(true?
                                           (dylan%call nil !select-test
                                                       !select-target ,code)))
                                       matches)))))
                           (t (dylan%error "select: bad match list ~a"
                                           (printed-form match-list))))))
               (if (null consequents)
                   (funcall continue `(,new-match ,compiled-sharp-f) mod-vars)
                   (compile-forms consequents mod-vars bound-vars compiler
                                  multiple-values?
                                  (lambda (consequent-code mod-vars)
                                    (funcall continue
                                             `(,new-match ,@consequent-code)
                                             mod-vars))))))))
      (let ((target (car e))
            (test (cadr e)))
        (compile-forms
         (list target test) module-vars bound-vars compiler nil
         (lambda (expr-codes mod-vars)
           (let ((target (car expr-codes))
                 (test (cadr expr-codes)))
             (labels
                 ((walk (clauses compiled mod-vars)
                    (if (null clauses)
                        (funcall
                         continue
                         `(let ((!select-target ,target)
                                (!select-test ,test))
                            (cond
                              ,@(reverse compiled)
                              ,@(if have-default?
                                    '()
                                    `((t (dylan-call dylan/error
                                                     "select: no clause matches ~s"
                                                     !select-target))))))
                         mod-vars)
                        (if have-default?
                            (dylan%error "select: the else: clause must be the last")
                            (compile-clause (car clauses) mod-vars
                                            (lambda (code mod-vars)
                                              (walk (cdr clauses)
                                                    (cons code compiled)
                                                    mod-vars)))))))
               (walk (cddr e) '() mod-vars)))))))))

;;; FOR

(defun compile-for-form (e module-vars bound-vars compiler
                         multiple-values? continue)
  (must-have-syntax e 2 "for")
  (let ((bindings (car e))
        (end-test (cadr e))
        (body (cddr e)))
    (unless (and (proper-list? bindings)
                 (every (lambda (x)
                          (and (list-of-length? x 3) (variable-name? (car x))))
                        bindings))
      (syntax-error "for" "bad variable clauses ~a" bindings))
    (unless (proper-list? end-test)
      (syntax-error "for" "bad end test ~a" end-test))
    (check-names-once "for" (mapcar #'car bindings))
    (let ((vars (mapcar (lambda (x) (variable->lexical (car x))) bindings))
          (inits (mapcar #'cadr bindings))
          (steps (mapcar #'caddr bindings)))
      ;; The inits, the steps, the end test and results, and the body, as
      ;; the compiler to C expands their macros (Bugs10 B15)
      (let ((inner-bound (append vars bound-vars)))
        (compile-forms
         inits module-vars bound-vars compiler nil
         (lambda (init-code module-vars)
           (compile-forms
            steps module-vars inner-bound compiler nil
            (lambda (step-code module-vars)
              (compile-end-test
               end-test module-vars inner-bound compiler multiple-values?
               (lambda (end-code module-vars)
                 (compile-forms
                  body module-vars inner-bound compiler nil
                  (lambda (body-code module-vars)
                    ;; Scheme's DO, which makes fresh bindings for each
                    ;; iteration (CL's DO assigns to one set of bindings,
                    ;; which closures would share).  The steps are
                    ;; evaluated in the iteration's scope and passed on
                    ;; through temporaries.
                    (let ((temps (loop for i from 1 to (length vars)
                                       collect (new-name "!for/" (princ-to-string i) "/"))))
                      (funcall continue
                               `(block !for
                                  (let ,(mapcar #'list temps init-code)
                                    (tagbody
                                     !for/top
                                       (let ,(mapcar #'list vars temps)
                                         (when ,(and end-code
                                                     `(true? ,(car end-code)))
                                           (return-from !for
                                             (progn ,@(or (cdr end-code)
                                                          (list 'dylan%false)))))
                                         ,@body-code
                                         (setq ,@(mapcan #'list
                                                         temps step-code)))
                                       (go !for/top))))
                               module-vars))))))))))))))
