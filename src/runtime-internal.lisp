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
;;;; This file contains the functions that are referenced only directly by
;;;; the output of the Dylan to Lisp compiler, rather than by user code
;;;; written in Dylan.
;;;;                                (was Thomas's src/runtime-internal.scm)
;;;;
;;;; Many of the functions here are just renamings of ordinary Lisp
;;;; functions.  The renaming keeps the compiler's output recognisable and
;;;; insulates it from redefinition of the corresponding Dylan names.

(in-package #:dylan)

(defun module-variable-shown (name)
  "The module variable whose Lisp name is NAME as the compiler to C shows
it: as the program writes it, (setter foo) for the setter variable
dylan/setter/foo/, its module after it (the compile-time environment's
as compile-time)."
  (let ((entry (gethash name *module-variable-names*)))
    (if entry
        (let ((module (dylan-symbol->string (cdr entry))))
          (format nil "~a@~a" (definition-name-string (car entry))
                  (string-left-trim "!" module)))
        ;; A name made in another image, by a compiled file's compilation
        (let* ((shown (module-variable-shown-1 name))
               (at (search "@!" shown))
               (shown (if at
                          (concatenate 'string (subseq shown 0 (1+ at))
                                       (subseq shown (+ at 2)))
                          shown)))
          (if (find #\@ shown)
              shown
              (concatenate 'string shown "@dylan-user"))))))

(defun module-variable-shown-1 (name)
  (let* ((string (symbol-name name))
         (prefix "DYLAN/SETTER/"))
    (if (and (> (length string) (1+ (length prefix)))
             (string= prefix string :end2 (length prefix))
             (char= #\/ (char string (1- (length string)))))
        (let* ((inner (subseq string (length prefix) (1- (length string))))
               (at (position #\@ inner :start 1))
               (base (if at (subseq inner 0 at) inner))
               (symbol (find-symbol base '#:dylan)))
          (format nil "(setter ~a)~a"
                  (if symbol (dylan-symbol->string symbol) (string-downcase base))
                  (if at (string-downcase (subseq inner at)) "")))
        (dylan-symbol->string name))))

(declaim (inline dylan%free-variable-ref))
(defun dylan%free-variable-ref (value name)
  (if (eq value the-unassigned-value)
      ;; As the compiler to C words it: the variable, with its module
      (dylan-call dylan/error
                  (format nil "the variable ~a has no value"
                          (module-variable-shown name)))
      value))

;;; Read-only module variables (chapter 5): DEFINE-CLASS and
;;; DEFINE-GENERIC-FUNCTION make them, and SET! and DEFINE may not assign
;;; them.  The defining forms themselves assign without the check, so a
;;; class or generic function can still be redefined.  The predefined
;;; classes are read-only too.  The predefined generic functions are not:
;;; chapter 7's own example assigns (SETTER ELEMENT).

(defvar *read-only-variables* (make-hash-table :test #'eq))

(do-symbols (symbol '#:dylan)
  (when (and (eq (symbol-package symbol) (find-package '#:dylan))
             (boundp symbol)
             (class? (symbol-value symbol))
             (eq symbol (class.debug-name (symbol-value symbol))))
    (setf (gethash symbol *read-only-variables*) t)))

(defun dylan%make-variable-read-only (variable)
  (setf (gethash variable *read-only-variables*) t))

(defun dylan%check-assignable (variable name)
  (when (gethash variable *read-only-variables*)
    (dylan-call dylan/error
                (format nil "~a holds a class or generic function and cannot be assigned"
                        (definition-name-string name)))))

(defun dylan%defined-as-class-p (variable)
  "Does the module VARIABLE hold the class a define-class made?"
  (and (gethash variable *read-only-variables*)
       (boundp variable)
       (class? (symbol-value variable))))

(defun dylan%check-not-class (variable name)
  "A definition of the variable a define-class defines -- define,
define-method, define-generic-function -- is an error, worded as the
compiler to C words it."
  (when (dylan%defined-as-class-p variable)
    (dylan-call dylan/error
                (format nil "~a is defined both as a class and otherwise"
                        (definition-name-string name)))))

(defun dylan%note-redefinition (variable name)
  "Chapter 4: DEFINE of a variable that already has a value warns."
  (when (and (boundp variable)
             (not (eq (symbol-value variable) the-unassigned-value)))
    (implementation-specific/warning "redefining variable ~a" (list name))))

(defun dylan%implicit-generic-function (generic-function)
  "Mark GENERIC-FUNCTION, which DEFINE-METHOD made, as made so."
  (setf (generic-function-data.implicit (generic-function-data generic-function)) t)
  generic-function)

(defun dylan%check-generic-function-definition (generic-function name
                                                nrequired keys rest?)
  "Signal an error unless a DEFINE-GENERIC-FUNCTION of NAME with this
parameter list is consistent with the existing GENERIC-FUNCTION.  One that
DEFINE-METHOD made takes the parameter list declared, if its methods are
congruent with it: DEFINE-METHOD gave it only what its first method had."
  (let ((data (generic-function-data generic-function))
        (keys (guarantee-keys keys)))
    (when (generic-function-data.implicit data)
      (let ((old-keys (generic-function-data.keys data))
            (old-rest? (generic-function-data.rest? data)))
        (setf (generic-function-data.keys data) keys
              (generic-function-data.rest? data) rest?)
        (when (or (/= nrequired (generic-function-data.nrequired data))
                  (some (lambda (method)
                          (let ((param-list (method.param-list method)))
                            (or (missing-required-keys-p data param-list)
                                (congruency-error data param-list))))
                        (generic-function-data.methods data)))
          (setf (generic-function-data.keys data) old-keys
                (generic-function-data.rest? data) old-rest?)
          (dylan-call dylan/error
                      (format nil "the parameter list of a method of ~a is not congruent with its generic function"
                              (dylan-symbol->string (if (consp name) (cadr name) name)))))
        (setf (generic-function-data.implicit data) nil
              (generic-function-data.cache data) nil)))
    (flet ((same-keys? (a b)
             (cond ((or (null a) (null b)) (and (null a) (null b)))
                   ((or (not (consp a)) (not (consp b))) (and (not (consp a)) (not (consp b))))
                   (t (and (subsetp a b) (subsetp b a))))))
      ;; As function-arguments gives them: :ANY, with which the runtime's
      ;; own functions such as make take any keywords, is #rest alone.
      (unless (and (= nrequired (generic-function-data.nrequired data))
                   (eq (and rest? t)
                       (and (or (generic-function-data.rest? data)
                                (eq (generic-function-data.keys data) :any))
                            t))
                   (same-keys? keys (let ((k (generic-function-data.keys data)))
                                      (if (eq k :any) nil k))))
        (dylan-call dylan/error
                    (format nil "define-generic-function: ~a is inconsistent with the existing generic function"
                            (definition-name-string name)))))))

(defun dylan%stale-exit ()
  "Signal that an escape was called after its form returned
(CALL-WITH-ESCAPE-CONTINUATION), as a compiled program does."
  (dylan-call dylan/error "an exit procedure was called after its bind-exit returned"))

(defun dylan%call/cc (receiver)
  "Used for BIND-EXIT and HANDLER-CASE.  Dylan only ever escapes with its
continuations, so a CATCH/THROW pair suffices."
  (call-with-escape-continuation receiver))

(defun dylan%dotimes (count result-fn fn)
  ;; Used for the DOTIMES special form.  A count that is not a Lisp real
  ;; (an extended float, or no number) is compared by Dylan's <, as a
  ;; compiled program compares every count.
  (if (realp count)
      (loop for n from 0
            do (if (>= n count)
                   (return (funcall result-fn n))
                   (funcall fn n)))
      (loop for n from 0
            do (if (true? (dylan-call dylan/< n count))
                   (funcall fn n)
                   (return (funcall result-fn n))))))

(defun dylan%while (test thunk)
  ;; Used for the UNTIL and WHILE special forms
  (loop while (funcall test) do (funcall thunk) finally (return dylan%false)))

;;; A combination.  The operands are evaluated left to right, then the
;;; operator, as DYLAN%APPLY below does with thunks (it remains for code
;;; compiled before DYLAN%CALL existed).  A call of one of the functions in
;;; *FAST-PATHS* with the right number of arguments is compiled inline for
;;; the arguments its fast paths handle, while their guards hold.

(defvar *fast-paths* '()
  "Entries (OPERATOR NARGS GUARD TEST-FN EXPANSION-FN): when TEST-FN's form
of the argument variables is true and GUARD is, the call is EXPANSION-FN's
form of them.  NARGS :N-ARY means any number of arguments from two up, and
the functions then take the list of argument variables.  An operator may
have several entries for the same NARGS, tried in the order defined.")

(defvar *fast-path-variables* (make-hash-table :test 'eq)
  "A module variable -> the guards of the fast paths that do the work of
the function it held when they were made: an operator in *FAST-PATHS*, or
a generic function behind one (runtime-fast-paths.lisp).  Chapter 7: such
a variable may be assigned, and SET! of it turns those fast paths off.")

(defun fast-path-guards (variable)
  "The guards of the fast paths that assigning the module variable
VARIABLE (or the program's copy of it) turns off."
  (gethash (or (get variable 'library-variable) variable) *fast-path-variables*))

;;; A program's copies of the library's variables.  Chapter 7 lets a
;;; program assign one of the library's functions' variables; that changes
;;; what the program finds there, and not the library's own functions,
;;; which go on calling the functions they were made with, as in a compiled
;;; program, whose library is compiled apart.  So the program's code reads
;;; and assigns a copy of each such variable (NAME->MODULE-VARIABLE,
;;; comp-util.lisp): a special variable of its own, made once the library
;;; is loaded (runtime-fast-paths.lisp), and given the library's value
;;; again for each new program.  A class's variable, which nothing may
;;; assign, is not copied.

(defun make-program-variables ()
  (dolist (variable dylan%predefined-variables)
    (when (and (boundp variable)
               (not (class? (symbol-value variable)))
               (not (get variable 'program-variable)))
      (let ((copy (new-name "!program/" variable "/")))
        (proclaim `(special ,copy))
        (setf (get variable 'program-variable) copy
              (get copy 'library-variable) variable))))
  (reset-program-variables))

(defun reset-program-variables ()
  "Give each of the program's copies of the library's variables the
library's value."
  (dolist (variable dylan%predefined-variables)
    (let ((copy (get variable 'program-variable)))
      (when copy
        (setf (symbol-value copy) (symbol-value variable))))))

(defmacro define-fast-path (operator guard args test expansion)
  "ARGS is a list of variables, or a single variable for an :N-ARY fast
path."
  (let ((nargs (if (listp args) (length args) :n-ary))
        (lambda-list (if (listp args) args (list args))))
    `(progn
       (defvar ,guard nil)
       (setf *fast-paths*
             (append (remove-if (lambda (entry)
                                  (and (eq (first entry) ',operator)
                                       (eql (second entry) ',nargs)
                                       (eq (third entry) ',guard)))
                                *fast-paths*)
                     (list (list ',operator ',nargs ',guard
                                 (lambda ,lambda-list ,test)
                                 (lambda ,lambda-list ,expansion)))))
       ',operator)))

(defparameter +many-arguments+ 32
  "Past this many arguments, a call collects each argument as it is
evaluated, so that the host compiler does not keep them all live at once,
and reads a module variable among them with an out-of-line check: the
host compiler's time and memory grow with the square of their number.")

(defmacro dylan%call (multiple-values? operator &rest operands)
  ;; Chapter 3 lets the function be evaluated before, during or after the
  ;; arguments; it is evaluated first, as in a compiled program, and then
  ;; the arguments, left to right.
  (when (> (length operands) +many-arguments+)
    (let ((fn (gensym "FN"))
          (args (gensym "ARGS")))
      (return-from dylan%call
        `(let ((,fn ,operator)
               (,args '()))
           ,@(mapcar (lambda (operand)
                       `(push (locally (declare (notinline dylan%free-variable-ref))
                                ,operand)
                              ,args))
                     operands)
           (apply (dylan%function ,fn) ,multiple-values? next-method/not-generic
                  (nreverse ,args))))))
  (let* ((fn (gensym "FN"))
         (vars (loop repeat (length operands) collect (gensym "ARG")))
         (nargs (length operands))
         ;; The program's copy of a library variable has the library's
         ;; fast paths, which assigning it turns off.
         (key (and (symbolp operator)
                   (or (get operator 'library-variable) operator)))
         (fast (and key
                    (or (remove-if-not (lambda (entry)
                                         (and (eq (first entry) key)
                                              (eql (second entry) nargs)))
                                       *fast-paths*)
                        (and (>= nargs 2)
                             (remove-if-not (lambda (entry)
                                              (and (eq (first entry) key)
                                                   (eq (second entry) :n-ary)))
                                            *fast-paths*)))))
         (general `(funcall (dylan%function ,fn) ,multiple-values?
                            next-method/not-generic ,@vars)))
    (flet ((call (entry fn)
             (if (eq (second entry) :n-ary)
                 (funcall fn vars)
                 (apply fn vars))))
      `(let* ((,fn ,operator) ,@(mapcar #'list vars operands))
         (cond ,@(mapcar (lambda (entry)
                           `((and ,(third entry) ,(call entry (fourth entry)))
                             ,(call entry (fifth entry))))
                         fast)
               (t ,general))))))

(defun float-overflowed (result)
  (error 'floating-point-overflow :operation 'arithmetic :operands (list result)))

(defmacro float-checked (form)
  "FORM, a float operation, done even if its value is not used: a result
too large for its format is an error (chapter 8), which SBCL would not
signal for an operation it drops as unused.  Its traps signal the error
first; the test keeps the operation."
  (let ((result (gensym "RESULT")))
    `(let ((,result ,form))
       (if (and (floatp ,result) (> (abs ,result) most-positive-long-float))
           (float-overflowed ,result)
           ,result))))

(defmacro define-real-fast-paths (guard &rest operators-and-lisp-functions)
  "Fast paths for two reals, answering what the Lisp function does."
  `(progn
     ,@(loop for (operator lisp-function boolean?) in operators-and-lisp-functions
             collect `(define-fast-path ,operator ,guard (a b)
                        `(and (realp ,a) (realp ,b))
                        ,(if boolean?
                             ``(bool (,',lisp-function ,a ,b))
                             ``(float-checked (,',lisp-function ,a ,b)))))))

(define-real-fast-paths *fast-binary+* (dylan/+ +))
(define-real-fast-paths *fast-binary-* (dylan/- -))
(define-real-fast-paths *fast-binary** (dylan/* *))
;;; More than two: + and * fold their arguments left to right, as the
;;; Dylan functions do.
(define-fast-path dylan/+ *fast-binary+* args
  `(and ,@(mapcar (lambda (a) `(realp ,a)) args))
  `(float-checked ,(cl:reduce (lambda (x y) `(+ ,x ,y)) args)))
(define-fast-path dylan/* *fast-binary** args
  `(and ,@(mapcar (lambda (a) `(realp ,a)) args))
  `(float-checked ,(cl:reduce (lambda (x y) `(* ,x ,y)) args)))
(define-real-fast-paths *fast-binary<* (dylan/< < t) (dylan/>= >= t))
(define-real-fast-paths *fast-binary=* (dylan/= = t))
(define-real-fast-paths *fast-binary<=* (dylan/> > t) (dylan/<= <= t))

;;; Characters compare by code (binary< and binary= on characters).
(defmacro define-character-fast-paths (&rest operators-and-lisp-functions)
  `(progn
     ,@(loop for (operator lisp-function) in operators-and-lisp-functions
             collect `(define-fast-path ,operator *fast-character-compare* (a b)
                        `(and (characterp ,a) (characterp ,b))
                        `(bool (,',lisp-function ,a ,b))))))

(define-character-fast-paths (dylan/= char=) (dylan/< char<) (dylan/> char>)
  (dylan/<= char<=) (dylan/>= char>=))

;;; Integers only: for them MODULO and REMAINDER answer what MOD and REM
;;; do.
(define-fast-path dylan/modulo *fast-modulo* (a b)
  `(and (integerp ,a) (integerp ,b) (not (zerop ,b)))
  `(mod ,a ,b))
(define-fast-path dylan/remainder *fast-remainder* (a b)
  `(and (integerp ,a) (integerp ,b) (not (zerop ,b)))
  `(rem ,a ,b))

(define-fast-path dylan/element *fast-element* (v i)
  `(and (simple-vector-p ,v) (typep ,i 'fixnum)
        (< -1 ,i (length (the simple-vector ,v))))
  `(svref ,v ,i))
(define-fast-path dylan/element *fast-string-element* (s i)
  `(and (stringp ,s) (typep ,i 'fixnum) (< -1 ,i (length (the string ,s))))
  `(char ,s ,i))
(define-fast-path dylan/setter/element/ *fast-setter-element* (v i x)
  `(and (simple-vector-p ,v) (typep ,i 'fixnum)
        (< -1 ,i (length (the simple-vector ,v))))
  `(setf (svref ,v ,i) ,x))
(define-fast-path dylan/setter/element/ *fast-string-setter-element* (s i c)
  `(and (typep ,s '(array character (*))) (typep ,i 'fixnum)
        (< -1 ,i (length (the string ,s)))
        (characterp ,c)
        ;; A <byte-string> holds only 8-bit characters.
        (or (< (char-code ,c) 256) (not (simple-string-p ,s))))
  `(setf (char ,s ,i) ,c))

(defun dylan%apply (multiple-values? operator-thunk &rest operand-thunks)
  "Used for combinations.  Forces left-to-right evaluation, the operator
first, and adds an initial NIL next-method argument."
  (let* ((operator (funcall operator-thunk))
         (rands (mapcar #'funcall operand-thunks)))
    (apply operator
           multiple-values?
           next-method/not-generic
           rands)))

(defun dylan%lisp-apply (fn &rest args)
  (apply #'apply fn args))

(defun dylan%dynamic-wind (before thunk after) ; Used for UNWIND-PROTECT
  "Call THUNK, then AFTER, the cleanup, however THUNK is left.  An escape
(a Dylan exit) that leaves it is stopped here, once the stack has unwound
to this frame, so that AFTER runs at the unwind-protect's own depth, as in
a compiled program (chapter 8) -- not on top of the code that took the
exit -- and is then taken on.  Any other unwind runs AFTER as it passes."
  (funcall before)
  (let ((exit nil) (returned nil))
    (block stopped
      (return-from dylan%dynamic-wind
        (unwind-protect (multiple-value-prog1 (funcall thunk)
                          (setf returned t))
          (if (and (not returned) *exit-in-progress*)
              (progn (setf exit *exit-in-progress*
                           *exit-in-progress* nil)
                     (return-from stopped))
              (funcall after)))))
    (funcall after)
    (escape-to (car exit) (cdr exit))))

(defun dylan%type-check (value class)   ; Used for BIND
  ;; Should signal a <type-error>!
  (dylan-call dylan/check-type value class))

(defvar dylan%unfilled (make-symbol "UNFILLED")
  "The value of a bind-methods name until its method is made.")

(defun dylan%filled (value name)        ; BIND-METHODS
  (if (eq value dylan%unfilled)
      (dylan-call dylan/error "the variable ~a has no value"
                  (dylan-symbol->string name))
      value))

(defun dylan%list (&rest args) args)                    ; BIND
(defun dylan%cons (a b) (cons a b))                     ; BIND
(defun dylan%car (pair) (car pair))                     ; BIND
(defun dylan%vector (&rest args) (coerce args 'simple-vector)) ; BIND
(defun dylan%vector-ref (v i) (aref v i))               ; BIND
(defun dylan%not (x) (not x))           ; DEFINE-GENERIC-FUNCTION, UNLESS
(defun dylan%eq? (a b) (eq a b))                        ; DEFINE-GENERIC-FUNCTION
(defun dylan%class? (x) (class? x))                     ; DEFINE-CLASS
(defun dylan%make-param-list (required next? rest? keys) ; METHOD
  (make-param-list required next? rest? keys))
(defun dylan%add-method (generic-function method)       ; DEFINE-METHOD
  (add-method generic-function method))
(defun dylan%null? (x) (null x))                        ; COND

;;; A list ends in ().  Walking onto any other tail that is not a pair, the
;;; list is improper: design note 16 makes that a <type-error>, of the tail.
(defun improper-list-tail (tail)
  (dylan-call dylan/error
              (dylan-call dylan/make <type-error> :value tail :type <list>)))
(declaim (inline list-rest))
(defun list-rest (rest)
  "REST, the cdr of a pair of a list being walked, if a list."
  (if (listp rest) rest (improper-list-tail rest)))

(defvar *fast-iterate-vector* nil)
(defvar *fast-iterate-list* nil)
(defvar *fast-iterate-range* nil)
(defvar *fast-iterate-deque* nil)
(defvar *fast-key=* nil)                ; See runtime-collections-table.lisp

(defun dylan%for-each (fn &rest collections)
  ;; A single simple vector or proper list is walked directly while no
  ;; method of the iteration protocol but the predefined ones could apply
  ;; to it (see runtime-fast-paths.lisp).
  (let ((collection (car collections)))
    (when (null (cdr collections))
      (flet ((visit (element)
               (let ((result (funcall fn nil next-method/not-generic element)))
                 (when (and result (car result))
                   (return-from dylan%for-each (funcall (car result)))))))
        (cond ((and (simple-vector-p collection) *fast-iterate-vector*)
               (dotimes (i (length collection))
                 (visit (svref collection i)))
               (return-from dylan%for-each dylan%false))
              ((and (listp collection) *fast-iterate-list*
                    (>= (dylan-list-length collection) 0))
               (loop for tail = collection then (list-rest (cdr tail))
                     while tail
                     do (visit (car tail)))
               (return-from dylan%for-each dylan%false))
              ;; Any other single collection, by the iteration protocol
              ;; (as COLLECTIONS-ITERATE does), without its lists: the
              ;; generic functions, which a program's methods change, as
              ;; for a compiled program's for-each
              ((subclass? (get-type collection) <collection>)
               (loop for state = (program-initial-state collection)
                       then (program-next-state collection state)
                     while state
                     do (visit (program-current-element collection state)))
               (return-from dylan%for-each dylan%false))))))
  ;; As a compiled program finds it: what is not a collection has no
  ;; initial-state alone, and among several, no key-sequence
  ;; (COLLECTIONS-ITERATE)
  (when (and (null (cdr collections))
             (not (subclass? (get-type (car collections)) <collection>)))
    (dylan-call dylan/initial-state (car collections)))
  (collections-iterate fn
                       (lambda (result) (and result (car result)))
                       dylan%false
                       collections
                       t))

(defun dylan%quasi (skeleton values)
  "Build the value of a backquote from its SKELETON (see QUASI-SKELETON in
compiler.lisp) and the VALUES of its unquoted expressions."
  (labels ((marker? (x name)
             (and (consp x) (eq (car x) name)
                  (consp (cdr x)) (integerp (cadr x)) (null (cddr x))))
           (value (x) (aref values (cadr x)))
           (contains-marker? (x)
             (cond ((or (marker? x 'dylan%qq-value) (marker? x 'dylan%qq-splice)
                        (marker? x 'dylan%qq-tail))
                    t)
                   ((consp x) (or (contains-marker? (car x))
                                  (contains-marker? (cdr x))))
                   ((and (vectorp x) (not (stringp x)))
                    (some #'contains-marker? x))
                   (t nil)))
           (fill-in (x)
             (cond ((not (contains-marker? x)) x)
                   ((marker? x 'dylan%qq-value) (value x))
                   ((consp x)
                    (let ((result '()) (tail nil))
                      (loop for rest = x then (cdr rest)
                            while (consp rest)
                            do (let ((e (car rest)))
                                 (cond ((marker? e 'dylan%qq-splice)
                                        (setf result
                                              (revappend
                                               ;; Converted as a compiled
                                               ;; program converts it, and
                                               ;; walked, which a dotted
                                               ;; list's tail ends
                                               (iterate->list
                                                #'identity
                                                (dylan-call dylan/as <list> (value e)))
                                               result)))
                                       ((marker? e 'dylan%qq-tail)
                                        (setf tail (value e)))
                                       (t (push (fill-in e) result))))
                            finally (unless (null rest) (setf tail (fill-in rest))))
                      (nreconc result tail)))
                   (t (coerce (fill-in (coerce x 'list)) 'simple-vector)))))
    (fill-in skeleton)))
