;;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;;
;;;; Macros, expanded at compile time.
;;;;
;;;; The manual calls and, or, cond, case, select, when, unless, while,
;;;; until, for, for-each, dotimes, handler-bind and handler-case macros
;;;; (chapters 8 and 13); they are defined here as rewrites of one form
;;;; into another, the way a program's own macros will be when the language
;;;; has them.  A macro is a function from a form to its expansion, kept in
;;;; *MACROS* under its name.  Expansions refer to library variables
;;;; through G and make their temporaries with TEMP (syntax.lisp), so a
;;;; program's own variables can neither capture nor be captured by them.
;;;;
;;;; Loops expand into local methods that call themselves in tail
;;;; position, which the back end turns into jumps.

(in-package #:dylan-compiler)

(defvar *module* nil "The DYLAN-MODULE forms are being converted in.")

(defvar *macros* (make-hash-table :test #'eq)
  "Macro name -> function of the whole form answering its expansion.")

(defun find-macro (name) (gethash name *macros*))

(defun expand-macro (form)
  (funcall (gethash (car form) *macros*) form))

(defmacro define-dylan-macro (name (form) &body body)
  `(setf (gethash ',name *macros*)
         (lambda (,form) ,@body)))

(defun body-form (forms)
  "FORMS as one form: a begin, or #f if there are none."
  (cond ((null forms) +false+)
        ((null (cdr forms)) (car forms))
        (t `(dylan::begin ,@forms))))

;;; Conditionals (chapter 8)

(define-dylan-macro and (form)
  (require-list form 1 "and")
  (labels ((walk (forms)
             (cond ((null forms) t)
                   ((null (cdr forms)) (car forms))
                   (t `(if ,(car forms) ,(walk (cdr forms)) ,+false+)))))
    (walk (cdr form))))

(define-dylan-macro or (form)
  (require-list form 1 "or")
  (labels ((walk (forms)
             (cond ((null forms) +false+)
                   ((null (cdr forms)) (car forms))
                   (t (let ((v (temp "or")))
                        `(dylan::bind ((,v ,(car forms)))
                           (if ,v ,v ,(walk (cdr forms)))))))))
    (walk (cdr form))))

(define-dylan-macro when (form)
  (require-list form 2 "when")
  `(if ,(second form) ,(body-form (cddr form)) ,+false+))

(define-dylan-macro unless (form)
  (require-list form 2 "unless")
  `(if ,(second form) ,+false+ ,(body-form (cddr form))))

;;; (cond (test consequent ...) ...)  A clause of a test alone answers the
;;; test's value.  else: and #t are ordinary true tests.

(define-dylan-macro cond (form)
  (require-list form 1 "cond")
  (labels ((walk (clauses)
             (if (null clauses)
                 +false+
                 (let ((clause (car clauses)))
                   (with-form (clause)
                     (require-list clause 1 "cond clause"))
                   (if (null (cdr clause))
                       (let ((v (temp "test")))
                         `(dylan::bind ((,v ,(car clause)))
                            (if ,v ,v ,(walk (cdr clauses)))))
                       `(if ,(car clause)
                            ,(body-form (cdr clause))
                            ,(walk (cdr clauses))))))))
    (walk (cdr form))))

;;; (case target (match-list consequent ...) ... [(else: consequent ...)])
;;; Matches are compared with id?; else: or #t matches when nothing else
;;; does, and must come last.  No match is an error.

(defun else-clause-p (clause)
  (or (eq (car clause) :else) (eq (car clause) t)))

(defun check-clauses (clauses what)
  "Check the clauses of a case or select; answer them and the else
clause's body (or :NONE)."
  (let ((else :none) (normal '()))
    (dolist (clause clauses)
      (with-form (clause)
        (unless (and (consp clause) (proper-list-p clause))
          (compile-error "~a: bad clause ~a" what (written clause)))
        (cond ((not (eq else :none))
               (compile-error "~a: the else: clause must be the last" what))
              ((else-clause-p clause) (setf else (cdr clause)))
              ((proper-list-p (car clause)) (push clause normal))
              (t (compile-error "~a: bad match list ~a" what (written (car clause)))))))
    (values (nreverse normal) else)))

(define-dylan-macro case (form)
  (require-list form 2 "case")
  (multiple-value-bind (clauses else) (check-clauses (cddr form) "case")
    ;; Chapter 8 forbids a match in two match lists; one list may repeat
    ;; it.  They are compared as case compares them, by id?.
    (let ((seen '()))
      (dolist (clause clauses)
        (with-form (clause)
          (let ((mine '()))
            (dolist (match (car clause))
              (when (member match seen :test #'dylan::id?)
                (compile-error "case: ~a appears in more than one match list" (written match)))
              (pushnew match mine :test #'dylan::id?))
            (setf seen (append mine seen))))))
    (let ((key (temp "key")))
      `(dylan::bind ((,key ,(second form)))
         ,(reduce (lambda (clause rest)
                    `(if (or ,@(mapcar (lambda (match)
                                         `(,(g "id?") ,key (quote ,match)))
                                       (car clause)))
                         ,(body-form (cdr clause))
                         ,rest))
                  clauses
                  :from-end t
                  :initial-value
                  (if (eq else :none)
                      `(,(g "error") "case: no clause matches ~s" ,key)
                      (body-form else)))))))

;;; (select target test (match-list consequent ...) ... [(else: ...)])
;;; Like case, but the matches are evaluated, and compared by calling test
;;; on the target and each in turn.

(define-dylan-macro dylan::select (form)
  (require-list form 3 "select")
  (multiple-value-bind (clauses else) (check-clauses (cdddr form) "select")
    (let ((target (temp "target"))
          (test (temp "test")))
      `(dylan::bind ((,target ,(second form))
                     (,test ,(third form)))
         ,(reduce (lambda (clause rest)
                    `(if (or ,@(mapcar (lambda (match) `(,test ,target ,match))
                                       (car clause)))
                         ,(body-form (cdr clause))
                         ,rest))
                  clauses
                  :from-end t
                  :initial-value
                  (if (eq else :none)
                      `(,(g "error") "select: no clause matches ~s" ,target)
                      (body-form else)))))))

;;; Iteration (chapter 8)

(define-dylan-macro dylan::while (form)
  (require-list form 2 "while")
  (let ((loop (temp "while")))
    `(dylan::bind-methods ((,loop ()
                             (if ,(second form)
                                 (dylan::begin ,@(cddr form) (,loop))
                                 ,+false+)))
       (,loop))))

(define-dylan-macro dylan::until (form)
  (require-list form 2 "until")
  (let ((loop (temp "until")))
    `(dylan::bind-methods ((,loop ()
                             (if ,(second form)
                                 ,+false+
                                 (dylan::begin ,@(cddr form) (,loop)))))
       (,loop))))

;;; (dotimes (var count [result]) body ...)  The body is evaluated with var
;;; bound to each integer from 0 below count; then result, with var bound
;;; to count.

(define-dylan-macro dotimes (form)
  (require-list form 2 "dotimes")
  (let ((spec (second form)))
    (unless (and (proper-list-p spec) (<= 2 (length spec) 3)
                 (variable-name-p (first spec)))
      (compile-error "dotimes: bad (var count [result]) ~a" (written spec)))
    (destructuring-bind (var count &optional (result +false+)) spec
      (let ((n (temp "count"))
            (i (temp "i"))
            (loop (temp "dotimes")))
        ;; The result's macros expanded before the body's, in the order
        ;; they are written, as in L (Bugs10 B15)
        `(dylan::bind ((,n ,count))
           (dylan::bind-methods
               ((,loop (,i)
                  (%in-order ((3))
                    (if (,(g "<") ,i ,n)
                        (dylan::begin
                          (dylan::bind ((,var ,i)) ,@(cddr form))
                          (,loop (,(g "+") ,i 1)))
                        (dylan::bind ((,var ,i)) ,result)))))
             (,loop 0)))))))

;;; (for ((var init step) ...) (end-test result ...) body ...)  Each pass
;;; binds the variables afresh: the inits are evaluated outside their
;;; scope, the steps inside it.

(define-dylan-macro dylan::for (form)
  (require-list form 3 "for")
  (let ((clauses (second form))
        (end (third form)))
    (unless (and (proper-list-p clauses)
                 (every (lambda (c) (and (list-of-length-p c 3)
                                         (variable-name-p (car c))))
                        clauses))
      (compile-error "for: bad variable clauses ~a" (written clauses)))
    (unless (proper-list-p end)
      (compile-error "for: bad end test ~a" (written end)))
    (check-unique (mapcar #'first clauses) "for")
    ;; The macros of the inits, the steps, the end test and results, and
    ;; the body expanded in that order, as in L (Bugs10 B15)
    (let* ((loop (temp "for"))
           (again `(,loop ,@(mapcar #'third clauses)))
           (body (cdddr form))
           (steps (loop for k from 1 to (length clauses)
                        collect (list (1+ (length body)) k))))
      `(%in-order ,(loop for k from 1 to (length clauses) collect (list 2 k))
         (dylan::bind-methods
             ((,loop ,(mapcar #'first clauses)
                ,(if (null end)
                     `(%in-order ,steps (dylan::begin ,@body ,again))
                     `(%in-order (,@(mapcar (lambda (p) (cons 3 p)) steps) (1) (2))
                        (if ,(car end)
                            ,(body-form (cdr end))
                            (dylan::begin ,@body ,again))))))
           (,loop ,@(mapcar #'second clauses)))))))

;;; (for-each ((var collection) ...) (end-test result ...) body ...)
;;; The collections are walked together with the iteration protocol
;;; (chapter 12); the loop ends, answering #f, when any is exhausted.
;;; Several that are not all sequences are aligned by their keys instead
;;; (chapter 12, "Collection Alignment"), as do aligns them: the body sees
;;; the elements at each key they share (%ALIGNED-KEYS).

(define-dylan-macro dylan::for-each (form)
  (require-list form 3 "for-each")
  (let ((clauses (second form))
        (end (third form)))
    (unless (and (proper-list-p clauses) clauses
                 (every (lambda (c) (and (list-of-length-p c 2)
                                         (variable-name-p (car c))))
                        clauses))
      (compile-error "for-each: bad bindings ~a" (written clauses)))
    (unless (proper-list-p end)
      (compile-error "for-each: bad end test ~a" (written end)))
    (check-unique (mapcar #'first clauses) "for-each")
    (let* ((collections (mapcar (lambda (c) (declare (ignore c)) (temp "collection"))
                                clauses))
           (states (mapcar (lambda (c) (declare (ignore c)) (temp "state"))
                           clauses))
           (loop (temp "for-each"))
           (bindings `(dylan::bind ,(mapcar (lambda (c clause) `(,c ,(second clause)))
                                            collections clauses))))
      (flet ((pass (element-forms again)
               ;; The end test, the results and the body, once: each
               ;; variable bound to its ELEMENT-FORMS, then AGAIN.
               `(dylan::bind
                    ,(mapcar (lambda (clause e) `(,(first clause) ,e))
                             clauses element-forms)
                  ,(if (null end)
                       `(dylan::begin ,@(cdddr form) ,again)
                       `(if ,(car end)
                            ,(body-form (cdr end))
                            (dylan::begin ,@(cdddr form) ,again))))))
        (if (null (cdr clauses))
            `(,@bindings
              (dylan::bind-methods
                  ((,loop ,states
                     (if ,(first states)
                         ,(pass (list `(,(g "current-element") ,(first collections)
                                        ,(first states)))
                                `(,loop (,(g "next-state") ,(first collections)
                                         ,(first states))))
                         ,+false+)))
                (,loop (,(g "initial-state") ,(first collections)))))
            ;; Several collections: walked in step if all are sequences,
            ;; else by the keys they share (%ALIGNED-KEYS).  Both walks
            ;; call one local method, whose parameters are the program's
            ;; variables, so that the end test, the results and the body
            ;; are in the expansion once (Bugs10 C2).  By key, the first
            ;; state is the list of keys left and the others are #f.
            (let* ((seq (temp "sequences"))
                   (each (temp "for-each-pass"))
                   (walk loop)
                   (by-key (temp "for-each-key"))
                   (keys (first states))
                   (vars (mapcar #'first clauses))
                   (again `(if ,seq
                               (,walk ,@(mapcar (lambda (c s) `(,(g "next-state") ,c ,s))
                                                collections states))
                               (,by-key (,(g "cdr") ,keys)))))
              `(,@bindings
                (dylan::bind-methods
                    ((,each (,seq ,@vars ,@states)
                       ,(if (null end)
                            `(dylan::begin ,@(cdddr form) ,again)
                            `(if ,(car end)
                                 ,(body-form (cdr end))
                                 (dylan::begin ,@(cdddr form) ,again))))
                     (,walk ,states
                       ,(reduce (lambda (s rest) `(if ,s ,rest ,+false+))
                                states :from-end t
                                :initial-value
                                `(,each t
                                        ,@(mapcar (lambda (c s) `(,(g "current-element") ,c ,s))
                                                  collections states)
                                        ,@states)))
                     (,by-key (,keys)
                       (if (,(g "id?") ,keys '())
                           ,+false+
                           (,each ,+false+
                                  ,@(mapcar (lambda (c)
                                              `(,(g "%library-element") ,c (,(g "car") ,keys)
                                                ,(g "%no-default")))
                                            collections)
                                  ,keys
                                  ,@(mapcar (lambda (s) (declare (ignore s)) +false+)
                                            (cdr states))))))
                  (if (,(g "%sequences?") ,@collections)
                      (,walk ,@(mapcar (lambda (c) `(,(g "initial-state") ,c))
                                       collections))
                      (,by-key (,(g "%aligned-keys") (,(g "list") ,@collections))))))))))))

;;; Conditions (chapter 13)
;;;
;;; (handler-bind (type function [test: test] [description: string]) body ...)
;;; runs the body with a handler established; the runtime primitive does
;;; the work.  No test: means every condition of the type is handled.

(defun handler-options (options what)
  (let ((alist (keyword-options options '(:test :description) what)))
    (values (if (assoc :test alist) (cdr (assoc :test alist)) +false+)
            (if (assoc :description alist) (cdr (assoc :description alist)) +false+))))

(define-dylan-macro handler-bind (form)
  (require-list form 2 "handler-bind")
  (let ((spec (second form)))
    (with-form (spec)
      (require-list spec 2 "handler-bind handler"))
    (multiple-value-bind (test description) (handler-options (cddr spec) "handler-bind")
      `(%primitive :handler-bind ,(first spec) ,(second spec) ,test ,description
                   (method () ,@(cddr form))))))

;;; (handler-case protected-form
;;;   ((type [condition: var] [test: test] [description: string]) body ...)
;;;   ...)
;;;
;;; A handler that applies exits from the handler-case and then evaluates
;;; its body, with var bound to the condition.  The first clause is tried
;;; first: its handler is established innermost.  The handlers pass the
;;; body back out as a method, after the marker %handled, which no value
;;; of the protected form can be; the method is called once the exit is
;;; complete, as the handler-case's last call, so a call in the body's
;;; tail is the handler-case's tail call (as in L).

(define-dylan-macro handler-case (form)
  (require-list form 2 "handler-case")
  (let ((protected (second form))
        (clauses (cddr form)))
    (if (null clauses)
        protected
        (let ((handle (temp "handle"))
              (results (temp "results")))
          (let ((inner protected))
            (dolist (clause clauses)
              (with-form (clause)
                (unless (and (list-of-at-least-p clause 1)
                             (list-of-at-least-p (car clause) 1))
                  (compile-error "handler-case: bad clause ~a" (written clause)))
                (let* ((spec (car clause))
                       (alist (keyword-options (cdr spec)
                                               '(:condition :test :description)
                                               "handler-case"))
                       (var (cdr (assoc :condition alist)))
                       (condition (temp "condition"))
                       (next (temp "next-handler")))
                  (when var (require-variable-name var "handler-case condition:"))
                  ;; As handler-bind makes it, but with the macros of
                  ;; the protected form (inside INNER) expanded first, and
                  ;; then those of each clause's type, test, description
                  ;; and body, in the order they are written, as in L
                  ;; (Bugs10 B15)
                  (setf inner
                        `(%in-order ((6) (2) (4) (5) (3))
                           (%primitive :handler-bind
                                       ,(car spec)
                                       (method (,condition ,next)
                                         (,handle
                                          ,(g "%handled")
                                          (method ()
                                            ,(if var
                                                 `(dylan::bind ((,var ,condition))
                                                    ,@(cdr clause))
                                                 (body-form (cdr clause))))))
                                       ,(if (assoc :test alist) (cdr (assoc :test alist)) +false+)
                                       ,(if (assoc :description alist)
                                            (cdr (assoc :description alist))
                                            +false+)
                                       (method () ,inner)))))))
            ;; The protected form's values, or the marker and the body
            `(dylan::bind ((dylan::!rest ,results (dylan::bind-exit (,handle) ,inner)))
               (if (,(g "id?") (,(g "car") ,results) ,(g "%handled"))
                   ((,(g "car") (,(g "cdr") ,results)))
                   (,(g "apply") ,(g "values") ,results))))))))

;;; Backquote.  `x, ,x and ,@x are read as (quasiquote x), (unquote x) and
;;; (unquote-splicing x).  The expansion builds the new structure with
;;; runtime primitives, copying only what contains unquotes; nested
;;; backquotes are kept, their unquotes evaluated only at the matching
;;; depth.

(defun unquote-form-p (x name)
  (and (consp x) (eq (car x) name) (consp (cdr x)) (null (cddr x))))

(defun quasi (x depth)
  "The expansion of the template X at nesting DEPTH, and whether it holds
anything to evaluate (if not, the expansion is X quoted)."
  (cond ((unquote-form-p x 'dylan::unquote)
         (if (= depth 1)
             (values (cadr x) t)
             (quasi-list-of 'dylan::unquote (cadr x) (1- depth))))
        ((unquote-form-p x 'dylan::unquote-splicing)
         (if (= depth 1)
             (compile-error "unquote-splicing (,@) not in a list")
             (quasi-list-of 'dylan::unquote-splicing (cadr x) (1- depth))))
        ((unquote-form-p x 'dylan::quasiquote)
         (quasi-list-of 'dylan::quasiquote (cadr x) (1+ depth)))
        ((consp x)
         (if (and (= depth 1) (unquote-form-p (car x) 'dylan::unquote-splicing))
             (multiple-value-bind (rest live) (quasi (cdr x) depth)
               (declare (ignore live))
               ;; Any collection's elements are spliced, in the order
               ;; it iterates them, as the interactive implementation
               ;; splices them: (as <list> x), which is X if a list.
               (values `(%primitive :append2 (,(g "as") ,(g "<list>") ,(cadr (car x))) ,rest) t))
             (multiple-value-bind (head head-live) (quasi (car x) depth)
               (multiple-value-bind (rest rest-live) (quasi (cdr x) depth)
                 (if (or head-live rest-live)
                     (values `(%primitive :pair ,head ,rest) t)
                     (values `(quote ,x) nil))))))
        ((and (vectorp x) (not (stringp x)))
         (multiple-value-bind (list live) (quasi (coerce x 'list) depth)
           (if live
               (values `(%primitive :list->vector ,list) t)
               (values `(quote ,x) nil))))
        (t (values `(quote ,x) nil))))

(defun quasi-list-of (name x depth)
  "The expansion of (NAME X), where X is at DEPTH."
  (multiple-value-bind (inner live) (quasi x depth)
    (if live
        (values `(%primitive :pair (quote ,name)
                             (%primitive :pair ,inner (quote ())))
                t)
        (values `(quote (,name ,x)) nil))))

(define-dylan-macro dylan::quasiquote (form)
  (require-list form 2 "quasiquote" nil)
  (values (quasi (second form) 1)))
;;; Threads (CompilerPlan.md, Phase 7: an extension)
;;;
;;; (with-lock (lock) body ...) holds the lock while the body runs, and
;;; releases it however the body is left.

(define-dylan-macro dylan::with-lock (form)
  (require-list form 2 "with-lock")
  (unless (list-of-length-p (second form) 1)
    (compile-error "with-lock: needs (lock)"))
  (let ((lock (temp "lock")))
    `(dylan::bind ((,lock ,(first (second form))))
       (,(g "acquire-lock") ,lock)
       (unwind-protect (dylan::begin ,@(cddr form))
         (,(g "release-lock") ,lock)))))

;;; (dynamic-bind ((variable value) ...) body ...) gives each thread
;;; variable a new value in this thread while the body runs.

(define-dylan-macro dylan::dynamic-bind (form)
  (require-list form 2 "dynamic-bind")
  (let ((bindings (second form)))
    (unless (and (proper-list-p bindings)
                 (every (lambda (b) (and (list-of-length-p b 2) (variable-name-p (car b))))
                        bindings))
      (compile-error "dynamic-bind: bad bindings ~a" (written bindings)))
    (let ((news (mapcar (lambda (b) (declare (ignore b)) (temp "new")) bindings))
          (olds (mapcar (lambda (b) (declare (ignore b)) (temp "old")) bindings)))
      `(dylan::bind (,@(mapcar (lambda (new b) (list new (second b))) news bindings)
                     ,@(mapcar (lambda (old b) (list old (first b))) olds bindings))
         ,@(mapcar (lambda (b new) `(dylan::set! ,(first b) ,new)) bindings news)
         (unwind-protect (dylan::begin ,@(cddr form))
           ,@(mapcar (lambda (b old) `(dylan::set! ,(first b) ,old)) bindings olds))))))

;;; A program's own macros (CompilerPlan.md, milestone M11: an extension;
;;; the 1992 manual has none)
;;;
;;;   (define-macro name (parameter ...) body ...)
;;;
;;; at top level makes NAME, a variable of the current module, a macro: a
;;; call (name argument ...) is replaced, while compiling, by the value of
;;; the body run with the parameters bound to the argument forms, as a
;;; Common Lisp macro is.  The parameter list is a method's (#rest and
;;; #key too).  The expansion's names mean what they mean where the macro
;;; is used; (gensym) answers a fresh name no program can write.  A macro
;;; is exported and imported as a variable is, and a local variable of the
;;; same name hides it.
;;;
;;;   (define-for-macros form ...)
;;;
;;; runs the forms only while compiling, so that macros' bodies may call
;;; the functions they define.
;;;
;;; Bodies run in the Common Lisp implementation of Dylan (src/), loaded
;;; with the compiler, in a compile-time environment of their own: its
;;; dylan library (which has gensym), and what define-for-macros has
;;; defined.  It is the module DYLAN::COMPILE-TIME-MODULE makes, in which
;;; the interpreter runs them too.

(defvar *compile-time-variables* nil
  "The compile-time environment's module variables so far, or :NEW when
it has yet to be set up.")

(defvar *expansions* 0
  "Macro uses expanded so far in the top-level form being converted.")

(defvar *macro-literal-keys* nil
  "An EQ table: each list, string and vector a macro made while the program
was converted -> a key of its own (see PROGRAM-LITERAL-KEYS); or NIL.")

(defun note-macro-literals (expansion)
  "Give each list, string and vector in EXPANSION that the macro made, not
read from the source, a key of its own, so that the C has an object for
each, as the interpreter does, and does not merge equal ones."
  (when *macro-literal-keys*
    (let ((positions (and *source-file* (source-file-positions *source-file*))))
      (labels ((walk (x)
                 (loop while (and (or (consp x) (vectorp x))
                                  (not (gethash x *macro-literal-keys*))
                                  (not (and positions (gethash x positions))))
                       do (setf (gethash x *macro-literal-keys*)
                                (format nil "macro:~d" (hash-table-count *macro-literal-keys*)))
                          (cond ((consp x) (walk (car x)) (setf x (cdr x)))
                                ((stringp x) (return))
                                (t (map nil #'walk x) (return))))))
        (walk expansion)))))

(defvar *expansion-trace* nil
  "A stream to write each macro use and its expansion to, or NIL.")

;;; As in L: a top-level form whose conversion expands more macro uses
;;; than this has one that never stops.  Not a limit on how deep they
;;; nest, which a macro that does stop may take as deep as it likes.
(defparameter +max-expansions+ 100000)

(defun condition-text (e)
  "The message of the condition E, on one line."
  (let* ((text (dylan::host-error-text e))
         (text (if (and (> (length text) 7) (string= "Error: " text :end2 7))
                   (subseq text 7)
                   text)))
    (with-output-to-string (out)
      (let ((space nil))
        (loop for c across (string-trim '(#\Space #\Newline #\Tab) text)
              do (if (member c '(#\Space #\Newline #\Tab))
                     (setf space t)
                     (progn (when space (write-char #\Space out) (setf space nil))
                            (write-char c out))))))))

(defun compile-time-eval (form what)
  "Evaluate the Dylan FORM in the compile-time environment; answer its
value.  An error in it is a compile error, its message beginning with WHAT."
  (when (eq *compile-time-variables* :new)
    ;; A new program: what an earlier one's compile-time code did is
    ;; forgotten
    (dylan::forget-compile-time-world)
    (setf *compile-time-variables* '()))
  (handler-case
      (dylan::with-compile-time-module
        (let ((*standard-output* *error-output*)
              ;; No one is at a debugger: break reports and carries on
              (dylan::*batch* t)
              (result nil))
          (dylan::compile-expression
           form nil *compile-time-variables*
           (lambda (new preamble output)
             (setf *compile-time-variables* (append new *compile-time-variables*))
             ;; A host error is the Dylan error it reflects, which the
             ;; form's own handlers see first, as when the program runs.
             (setf result (dylan::dylan%catch-all-conditions
                           (lambda ()
                             (dylan::implementation-specific/eval
                              (append preamble (list output))))))))
          result))
    (compile-error (e) (error e))
    (error (e) (compile-error "~a: ~a" what (condition-text e)))))

(defun define-user-macro (form)
  (require-list form 3 "define-macro")
  (destructuring-bind (name parameters &rest body) (cdr form)
    (unless (simple-variable-name-p name)
      (compile-error "define-macro: ~a is not a name" (dylan-form-string name)))
    (unless (proper-list-p parameters)
      (compile-error "define-macro ~a: bad parameter list ~a" name (written parameters)))
    ;; A second define-macro replaces the macro for the forms after it.
    (let ((var (defining-module-var *module* name "define-macro" t)))
      (when (module-var-definitions var)
        (compile-error "define-macro: ~a is defined as a variable too" name))
      (setf (module-var-macro var)
            (cons name (compile-time-eval `(dylan::method ,parameters ,@body)
                                          (format nil "define-macro ~a" (name-string name))))))))

(defun eval-for-macros (form)
  (unless (proper-list-p form)
    (compile-error "define-for-macros: bad syntax"))
  (dolist (f (cdr form))
    (with-form (f)
      (compile-time-eval f "define-for-macros"))))

(defun user-macro (name env)
  "The macro the operator NAME names, if it is one: (name . expander)."
  (and (simple-variable-name-p name)
       (not (lookup-lexical name env))
       *module*
       (module-var-macro (lookup-module-var *module* name))))

(defmacro with-expansion ((form) &body body)
  "BODY, converting the expansion of FORM, a use of a macro, counted in
*EXPANSIONS*, so that a macro that never stops expanding is found."
  `(progn
     (when (> (incf *expansions*) +max-expansions+)
       (compile-error "macro ~a: macros expanded ~d times in one form -- one never stops?"
                      (car ,form) +max-expansions+))
     ,@body))

(defun expand-user-macro (form)
  (let ((macro (user-macro (car form) '())))
    (unless (proper-list-p form)
      (compile-error "~a: a call of a macro must be a proper list" (car form)))
    (unless (dylan::macro-arguments-fit-p (cdr macro) (length (cdr form)))
      (compile-error "macro ~a: wrong number of arguments in ~a"
                     (car macro) (dylan-form-string form)))
    (let ((expansion
            (handler-case (let ((dylan::*batch* t)   ; as in COMPILE-TIME-EVAL
                                ;; What the body writes goes to the standard
                                ;; error, as define-for-macros output does,
                                ;; not into the -E listing (Bugs10 C12)
                                (*standard-output* *error-output*))
                            ;; A host error in the body is the Dylan error
                            ;; it reflects, which the body's own handlers
                            ;; see first (chapter 16).
                            (dylan::with-compile-time-module
                              (dylan::dylan%catch-all-conditions
                               (lambda ()
                                 (apply (cdr macro) nil dylan::next-method/not-generic
                                        (cdr form))))))
              (compile-error (e) (error e))
              (error (e)
                (compile-error "macro ~a: ~a" (car macro) (condition-text e))))))
      (when (dylan::circular-form-p expansion)
        (compile-error "macro ~a: its expansion is circular" (car macro)))
      (note-macro-literals expansion)
      (when *expansion-trace*
        (format *expansion-trace* "~@[~a: ~]~a~%  => ~a~%"
                (and *location* (location-string *location*))
                (dylan-form-string form) (dylan-form-string expansion)))
      expansion)))

(defun dylan-form-string (form)
  (with-output-to-string (s)
    (let ((*standard-output* s))
      (dylan::dylan-write form))))
