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
;;;; This file contains the Dylan -> Common Lisp compiler and routines
;;;; needed ONLY at compilation time.  Support routines that are also
;;;; needed when Dylan programs run are located in generic.lisp (generic
;;;; operator dispatch), class.lisp (class heterarchy), and support.lisp
;;;; (general support routines).            (was Thomas's src/compiler.scm)
;;;;
;;;; The Scheme original emitted Scheme; this emits Common Lisp.  The
;;;; correspondences are the obvious ones -- BEGIN became PROGN, SET!
;;;; became SETQ, dotted lambda lists became &REST, LETREC became LET plus
;;;; SETQ, and Scheme's CASE (which compares with EQV? and spells its
;;;; default ELSE) became a COND over MEMBER, since Common Lisp's CASE
;;;; would read a clause whose key list is (t) as the default.

(in-package #:dylan)

;;; Normal external entry points for compilation

(defvar *dylan-macros* (make-hash-table :test #'eq)
  "The Lisp name of a module variable -> (dylan-name . expander), for
define-macro; see Macros, below.")

(defvar *defined-names* (make-hash-table :test #'eq)
  "The Lisp names of the module variables that a definition compiled so
far defines, whether or not it has run -- one inside a method never
called, say: a define-macro of one is refused, as the compiler to C,
which sees the whole program, refuses it.")

(defvar *expansions* 0
  "Macro expansions so far in the top-level form being compiled.")

;;; Top level, as the compiler to C has it: the form compile-expression is
;;; given, the forms of a top-level begin, and the expansion of a
;;; top-level macro call.  define-module, define-macro and
;;; define-for-macros are allowed there alone -- not in a when, an if or
;;; a call, though no method encloses them.

(defvar *top-level-forms* '()
  "The forms being compiled that are at top level.")

(defvar *at-top-level* nil
  "Whether the special form being compiled is at top level.")

(defun check-top-level (what bound-vars)
  (unless (and *at-top-level* (null bound-vars))
    (dylan%error (format nil "~a must be at top level" what))))

(defun compile-expression (e multi-value mod-vars continue)
  "E is a single Dylan expression.  MULTI-VALUE is an expression to be
passed as the multi-value vector (or NIL) at runtime.  MOD-VARS is a list
of pre-existing module variables.  CONTINUE is a function that receives:
  a: the list of newly created module variables,
  b: the preamble (definitions of free variables, refs, sets),
  c: the output code."
  ;; DEFVAR, not DEFPARAMETER: a variable some file already loaded has
  ;; defined keeps its value.
  ;; A count of its own: bound, not set, so that a macro body or a
  ;; define-for-macros compiled in the middle of a top-level form does not
  ;; reset that form's count (Bugs10 L12)
  (let ((*expansions* 0)
        (*top-level-forms* (list e))
        (*at-top-level* nil))
  (flet ((define-module-variable (name)
           `(defvar ,(name->module-variable name) ',the-unassigned-value))
         (define-module-getter (name)
           `(defun ,(name->module-getter name) ()
              ,(name->module-variable name)))
         (define-module-setter (name)
           `(defun ,(name->module-setter name) (new-value)
              (setq ,(name->module-variable name) new-value))))
    (really-compile
     e mod-vars '() multi-value
     (lambda (compiled-output free-vars)
       (let* ((need-getter/setters
                (if (null free-vars)
                    '()
                    (set-difference free-vars mod-vars #'member)))
              (need-definition
                (set-difference need-getter/setters
                                dylan%predefined-variables #'member)))
         (funcall continue
                  need-definition
                  `(,@(mapcar #'define-module-variable need-definition)
                    ,@(mapcar #'define-module-getter need-getter/setters)
                    ,@(mapcar #'define-module-setter need-getter/setters))
                  compiled-output)))))))

(defparameter dylan%lisp-names-of-predefined-names
  `((* dylan/*)                                     ; Method
    (+ dylan/+)                                     ; Method
    (- dylan/-)                                     ; Method
    (/ dylan//)                                     ; Method
    (/= dylan//=)                                   ; Method
    (< dylan/<)                                     ; Method
    (<= dylan/<=)                                   ; Method
    (<abort> <abort>)                               ; Class
    (<array> <array>)                               ; Class
    (<byte-string> <byte-string>)                   ; Class
    (<character> <character>)                       ; Class
    (<class> <class>)                               ; Class
    (<collection> <collection>)                     ; Class
    (<complex> <complex>)                           ; Class
    (<condition> <condition>)                       ; Class
    (<deque> <deque>)                               ; Class
    (<double-float> <double-float>)                 ; Class
    (<empty-list> <empty-list>)                     ; Class
    (<error> <error>)                               ; Class
    (<explicit-key-collection>                      ; Class
     <explicit-key-collection>)
    (<extended-float> <extended-float>)             ; Class
    (<float> <float>)                               ; Class
    (<function> <function>)                         ; Class
    (<generic-function> <generic-function>)         ; Class
    (<integer> <integer>)                           ; Class
    (<keyword> <keyword>)                           ; Class
    (<list> <list>)                                 ; Class
    (<method> <method>)                             ; Class
    (<mutable-collection> <mutable-collection>)     ; Class
    (<mutable-explicit-key-collection>              ; Class
     <mutable-explicit-key-collection>)
    (<mutable-sequence> <mutable-sequence>)         ; Class
    (<number> <number>)                             ; Class
    (<object> <object>)                             ; Class
    (<pair> <pair>)                                 ; Class
    (<range> <range>)                               ; Class
    (<ratio> <ratio>)                               ; Class
    (<rational> <rational>)                         ; Class
    (<real> <real>)                                 ; Class
    (<rectangular-complex> <rectangular-complex>)   ; Class
    (<restart> <restart>)                           ; Class
    (<sequence> <sequence>)                         ; Class
    (<serious-condition> <serious-condition>)       ; Class
    (<simple-error> <simple-error>)                 ; Class
    (<simple-object-vector> <simple-object-vector>) ; Class
    (<simple-restart> <simple-restart>)             ; Class
    (<simple-warning> <simple-warning>)             ; Class
    (<single-float> <single-float>)                 ; Class
    (<singleton> <singleton>)                       ; Class
    (<slot-descriptor> <slot-descriptor>)           ; Class
    (<stretchy-vector> <stretchy-vector>)           ; Class
    (<string> <string>)                             ; Class
    (<symbol> <symbol>)                             ; Class
    (<table> <table>)                               ; Class
    (<type-error> <type-error>)                     ; Class
    (<unicode-string> <unicode-string>)             ; Class
    (<vector> <vector>)                             ; Class
    (<warning> <warning>)                           ; Class
    (= dylan/=)                                     ; Method
    (=hash dylan/=hash)                             ; Generic-Function
    (> dylan/>)                                     ; Method
    (>= dylan/>=)                                   ; Method
    (id? dylan/id?)                                 ; Method
    (abort dylan/abort)                             ; Sealed-Function
    (abs dylan/abs)                                 ; Generic-Function
    (acos dylan/acos)                               ; Generic-Function
    (acosh dylan/acosh)                             ; Generic-Function
    (add dylan/add)                                 ; Generic-Function
    (add! dylan/add!)                               ; G.F. Method
    (add-method dylan/add-method)                   ; Generic-Function
    (add-new dylan/add-new)                         ; Generic-Function
    (add-new! dylan/add-new!)                       ; Generic-Function
    (add-slot dylan/add-slot)                       ; Generic-Function
    (all-superclasses dylan/all-superclasses)       ; Generic-Function
    (always dylan/always)                           ; Method
    (angle dylan/angle)                             ; Generic-Method
    (any? dylan/any?)                               ; Generic-Function
    (append dylan/append)                           ; Generic-Function
    (applicable-method? dylan/applicable-method?)   ; Generic-Function
    (apply dylan/apply)                             ; Function
    (aref dylan/aref)                               ; Generic-Function
    (as dylan/as)                                   ; Generic-Function
    (as-lowercase dylan/as-lowercase)               ; G.F. Method
    (as-lowercase! dylan/as-lowercase!)             ; G.F. Method
    (as-uppercase dylan/as-uppercase)               ; G.F. Method
    (as-uppercase! dylan/as-uppercase!)             ; G.F. Method
    (ash dylan/ash)                                 ; Generic-Method
    (asin dylan/asin)                               ; Generic-Function
    (asinh dylan/asinh)                             ; Generic-Function
    (atan dylan/atan)                               ; Generic-Function
    (atan2 dylan/atan2)                             ; Generic-Function
    (atanh dylan/atanh)                             ; Generic-Function
    (binary* dylan/binary*)                         ; Generic-Function
    (binary+ dylan/binary+)                         ; Generic-Function
    (binary- dylan/binary-)                         ; Generic-Function
    (binary-gcd dylan/binary-gcd)                   ; Generic-Method
    (binary-lcm dylan/binary-lcm)                   ; Generic-Method
    (binary/ dylan/binary/)                         ; Generic-Function
    (binary< dylan/binary<)                         ; Generic-Function
    (binary= dylan/binary=)                         ; Generic-Function
    (break dylan/break)                             ; Sealed-Function
    (caaar dylan/caaar)                             ; Method
    (caadr dylan/caadr)                             ; Method
    (caar dylan/caar)                               ; Method
    (cadar dylan/cadar)                             ; Method
    (caddr dylan/caddr)                             ; Method
    (cadr dylan/cadr)                               ; Method
    (car dylan/car)                                 ; Method
    (cdaar dylan/cdaar)                             ; Method
    (cdadr dylan/cdadr)                             ; Method
    (cdar dylan/cdar)                               ; Method
    (cddar dylan/cddar)                             ; Method
    (cdddr dylan/cdddr)                             ; Method
    (cddr dylan/cddr)                               ; Method
    (cdr dylan/cdr)                                 ; Method
    (ceiling dylan/ceiling)                         ; Generic-Function
    (ceiling/ dylan/ceiling/)                       ; Generic-Function
    (cerror dylan/cerror)                           ; Sealed-Function
    (check-type dylan/check-type)                   ; Sealed-Function
    (choose dylan/choose)                           ; Generic-Function
    (choose-by dylan/choose-by)                     ; Generic-Function
    (class-for-copy dylan/class-for-copy)           ; Generic-Function
    (complement dylan/complement)                   ; Method
    (compose dylan/compose)                         ; Method
    (concatenate dylan/concatenate)                 ; Generic-Function
    (concatenate-as dylan/concatenate-as)           ; Generic-Function
    (condition-format-arguments                     ; Generic-Function
     dylan/condition-format-arguments)
    (condition-format-string                        ; Generic-Function
     dylan/condition-format-string)
    (conjoin dylan/conjoin)                         ; Method
    (cons dylan/cons)                               ; Method
    (copy-sequence dylan/copy-sequence)             ; Generic-Function
    (copy-state dylan/copy-state)                   ; Generic-Function
    (cos dylan/cos)                                 ; Generic-Function
    (cosh dylan/cosh)                               ; Generic-Function
    (current-element dylan/current-element)         ; Generic-Function
    (current-key dylan/current-key)                 ; Generic-Function
    (curry dylan/curry)                             ; Method
    (default-handler dylan/default-handler)         ; Generic-Function
    (denominator dylan/denominator)                 ; Generic-Method
    (dimensions dylan/dimensions)                   ; Generic-Function
    (direct-subclasses dylan/direct-subclasses)     ; Generic-Function
    (direct-superclasses dylan/direct-superclasses) ; Generic-Function
    (disjoin dylan/disjoin)                         ; Method
    (do dylan/do)                                   ; Generic-Function
    (do-handlers dylan/do-handlers)                 ; Sealed-Function
    (element dylan/element)                         ; Generic-Function
    (empty? dylan/empty?)                           ; Generic-Function
    (error dylan/error)                             ; Sealed-Function
    (even? dylan/even?)                             ; Generic-Function
    (every? dylan/every?)                           ; Generic-Function
    (exp dylan/exp)                                 ; Generic-Function
    (expt dylan/expt)                               ; Generic-Function
    (fill! dylan/fill!)                             ; Generic-Function
    (final-state dylan/final-state)                 ; G.F. Method
    (find-key dylan/find-key)                       ; Generic-Function
    (find-method dylan/find-method)                 ; Generic-Function
    (find-pair dylan/find-pair)                     ; Generic-Function
    (first dylan/first)                             ; Generic-Function
    (floor dylan/floor)                             ; Generic-Function
    (floor/ dylan/floor/)                           ; Generic-Function
    (freeze-methods dylan/freeze-methods)           ; Generic-Function
    (function-arguments dylan/function-arguments)   ; Generic-Function
    (gcd dylan/gcd)                                 ; Method
    (gensym dylan/gensym)                           ; Method (an extension: macros)
    (current-milliseconds dylan/current-milliseconds) ; Method (an extension: timing)
    (generic-function-methods                       ; Generic-Function
     dylan/generic-function-methods)
    (identity dylan/identity)                       ; Method
    (imag-part dylan/imag-part)                     ; Generic-Method
    (init-function dylan/init-function)             ; Generic-Function
    (init-keyword dylan/init-keyword)               ; Generic-Function
    (init-value dylan/init-value)                   ; Generic-Function
    (initial-state dylan/initial-state)             ; Generic-Function
    (initialize dylan/initialize)                   ; Generic-Function
    (instance? dylan/instance?)                     ; Generic-Function
    (integral? dylan/integral?)                     ; Generic-Function
    (intersection dylan/intersection)               ; Generic-Function
    (key-sequence dylan/key-sequence)               ; Generic-Function
    (last dylan/last)                               ; Generic-Function
    (lcm dylan/lcm)                                 ; Method
    (list dylan/list)                               ; Method
    (list* dylan/list*)                             ; Method
    (log dylan/log)                                 ; Generic-Function
    (logand dylan/logand)                           ; Generic-Method
    (logandc1 dylan/logandc1)                       ; Generic-Method
    (logandc2 dylan/logandc2)                       ; Generic-Method
    (logbit? dylan/logbit?)                         ; Generic-Method
    (logeqv dylan/logeqv)                           ; Generic-Method
    (logior dylan/logior)                           ; Generic-Method
    (lognand dylan/lognand)                         ; Generic-Method
    (lognor dylan/lognor)                           ; Generic-Method
    (lognot dylan/lognot)                           ; Generic-Method
    (logorc1 dylan/logorc1)                         ; Generic-Method
    (logorc2 dylan/logorc2)                         ; Generic-Method
    (logxor dylan/logxor)                           ; Generic-Method
    (magnitude dylan/magnitude)                     ; Generic-Function
    (make dylan/make)                               ; Generic-Function
    (make-polar dylan/make-polar)                   ; Generic-Function
    (make-read-only dylan/make-read-only)           ; Generic-Function
    (make-rectangular dylan/make-rectangular)       ; Generic-Function
    (map dylan/map)                                 ; Generic-Function
    (map-as dylan/map-as)                           ; Generic-Function
    (map-into dylan/map-into)                       ; Generic-Function
    (max dylan/max)                                 ; Method
    (member? dylan/member?)                         ; Generic-Function
    (method-specializers dylan/method-specializers) ; Generic-Function
    (min dylan/min)                                 ; Method
    (modulo dylan/modulo)                           ; Generic-Function
    (negative? dylan/negative?)                     ; Generic-Function
    (next-state dylan/next-state)                   ; Generic-Function
    (not dylan/not)                                 ; Function
    (numerator dylan/numerator)                     ; Generic-Method
    (object-class dylan/object-class)               ; Generic-Function
    (odd? dylan/odd?)                               ; Generic-Function
    (pop dylan/pop)                                 ; Generic-Function
    (pop-last dylan/pop-last)                       ; Generic-Function
    (positive? dylan/positive?)                     ; Generic-Function
    (previous-state dylan/previous-state)           ; G.F. Method
    (push dylan/push)                               ; Generic-Function
    (push-last dylan/push-last)                     ; Generic-Function
    (range dylan/range)                             ; Generic-Function
    (rcurry dylan/rcurry)                           ; Method
    (real-part dylan/real-part)                     ; Generic-Method
    (rationalize dylan/rationalize)                 ; Generic-Method
    (reduce dylan/reduce)                           ; Generic-Function
    (reduce1 dylan/reduce1)                         ; Generic-Function
    (remainder dylan/remainder)                     ; Generic-Function
    (remove dylan/remove)                           ; Generic-Function
    (remove! dylan/remove!)                         ; Generic-Function
    (remove-duplicates dylan/remove-duplicates)     ; Generic-Function
    (remove-duplicates! dylan/remove-duplicates!)   ; Generic-Function
    (remove-key! dylan/remove-key!)                 ; Generic-Function
    (remove-method dylan/remove-method)             ; Generic-Function
    (remove-slot dylan/remove-slot)                 ; Generic-Function
    (replace-elements! dylan/replace-elements!)     ; Generic-Function
    (replace-subsequence! dylan/replace-subsequence!) ; Generic-Function
    (restart-query dylan/restart-query)             ; Generic-Function
    (return-allowed? dylan/return-allowed?)         ; Generic-Function
    (return-description dylan/return-description)   ; Generic-Function
    (return-query dylan/return-query)               ; Generic-Function
    (reverse dylan/reverse)                         ; Generic-Function
    (reverse! dylan/reverse!)                       ; Generic-Function
    (round dylan/round)                             ; Generic-Function
    (round/ dylan/round/)                           ; Generic-Function
    (seal dylan/seal)                               ; Generic-Function
    (second dylan/second)                           ; Generic-Function
    (shallow-copy dylan/shallow-copy)               ; Generic-Function
    (signal dylan/signal)                           ; Sealed-Function
    (sin dylan/sin)                                 ; Generic-Function
    (singleton dylan/singleton)                     ; Function
    (sinh dylan/sinh)                               ; Generic-Function
    (size dylan/size)                               ; G.F. Method
    (slot-allocation dylan/slot-allocation)         ; Generic-Function
    (slot-descriptor dylan/slot-descriptor)         ; Generic-Function
    (slot-descriptors dylan/slot-descriptors)       ; Generic-Function
    (slot-getter dylan/slot-getter)                 ; Generic-Function
    (slot-initialized? dylan/slot-initialized?)     ; Generic-Function
    (slot-setter dylan/slot-setter)                 ; Generic-Function
    (slot-type dylan/slot-type)                     ; Generic-Function
    (slot-value dylan/slot-value)                   ; Generic-Function
    (sort dylan/sort)                               ; Generic-Function
    (sort! dylan/sort!)                             ; Generic-Function
    (sorted-applicable-methods                      ; Generic-Function
     dylan/sorted-applicable-methods)
    (sqrt dylan/sqrt)                               ; Generic-Method
    (subclass? dylan/subclass?)                     ; Generic-Function
    (subsequence-position dylan/subsequence-position) ; Generic-Function
    (tan dylan/tan)                                 ; Generic-Function
    (tanh dylan/tanh)                               ; Generic-Function
    (third dylan/third)                             ; Generic-Function
    (truncate dylan/truncate)                       ; Generic-Function
    (truncate/ dylan/truncate/)                     ; Generic-Function
    (type-error-expected-type                       ; Generic-Function
     dylan/type-error-expected-type)
    (type-error-value dylan/type-error-value)       ; Generic-Function
    (unary- dylan/unary-)                           ; Generic-Function
    (unary/ dylan/unary/)                           ; Generic-Function
    (union dylan/union)                             ; Generic-Function
    (values dylan/values)                           ; Function
    (vector dylan/vector)                           ; Method
    (zero? dylan/zero?)                             ; Generic-Function
    ;;;;;;;;;;;;;;; SETTER VARIABLES
    (,(name->setter 'slot-value) dylan/setter/slot-value/)
    (,(name->setter 'element) dylan/setter/element/)
    (,(name->setter 'direct-superclasses) dylan/setter/direct-superclasses/)
    (,(name->setter 'current-element) dylan/setter/current-element/)
    (,(name->setter 'first) dylan/setter/first/)
    (,(name->setter 'second) dylan/setter/second/)
    (,(name->setter 'third) dylan/setter/third/)
    (,(name->setter 'last) dylan/setter/last/)
    (,(name->setter 'size) dylan/setter/size/)
    (,(name->setter 'aref) dylan/setter/aref/)
    (,(name->setter 'car) dylan/setter/car/)
    (,(name->setter 'cdr) dylan/setter/cdr/)
    (,(name->setter 'caar) dylan/setter/caar/)
    (,(name->setter 'cadr) dylan/setter/cadr/)
    (,(name->setter 'cdar) dylan/setter/cdar/)
    (,(name->setter 'cddr) dylan/setter/cddr/)
    (,(name->setter 'caaar) dylan/setter/caaar/)
    (,(name->setter 'caadr) dylan/setter/caadr/)
    (,(name->setter 'cadar) dylan/setter/cadar/)
    (,(name->setter 'caddr) dylan/setter/caddr/)
    (,(name->setter 'cdaar) dylan/setter/cdaar/)
    (,(name->setter 'cdadr) dylan/setter/cdadr/)
    (,(name->setter 'cddar) dylan/setter/cddar/)
    (,(name->setter 'cdddr) dylan/setter/cdddr/)
    ;;;;;;;;;;;;;;; CRL ADDITIONS
    (display dylan/display)
    (newline dylan/newline)
    (write-line dylan/write-line)
    (print dylan/print)
    ;;;;;;;;;;;;;;; Streams and printing (runtime-printing.lisp)
    (<stream> <stream>)
    (<string-stream> <string-stream>)
    (*standard-output* dylan/*standard-output*)
    (*standard-error* dylan/*standard-error*)
    (stream-contents dylan/stream-contents)
    (write dylan/write)
    (format dylan/format)
    (print-object dylan/print-object)
    ,@implementation-specific/additional-dylan-bindings))

(defparameter dylan%predefined-names
  (mapcar #'car dylan%lisp-names-of-predefined-names))

(defparameter dylan%predefined-variables
  (mapcar #'cadr dylan%lisp-names-of-predefined-names))

;;; Chapter 15: a symbol prints as it was first written, and the
;;; implementation's own names come first -- the variables the dylan
;;; module exports, in lower case, as in the compiler to C.
(dolist (name dylan%predefined-names)
  (let ((spelling (string-downcase (symbol-name name))))
    (unless (search "dylan/setter/" spelling)
      (remember-spelling name spelling))))

(defun compile-to-file (file-name &rest expressions)
  "Compile the Dylan EXPRESSIONS, writing the resulting Lisp program to
FILE-NAME.  The modules their define-module forms declare are defined
first, in the order of their uses, when compiling and again when the
program is loaded (chapter 12)."
  (let ((module-forms (top-level-module-forms expressions)))
    (dylan%predefine-modules module-forms)
    (compile-expression
     `(begin ,@expressions) nil '()
     (lambda (new-vars preamble-code compiled)
       (declare (ignore new-vars))      ; Not used
       (with-open-file (out file-name :direction :output
                                      :if-exists :supersede
                                      :if-does-not-exist :create)
         (format out ";;; Output generated by the CRL Dylan->Lisp compiler.~%")
         (implementation-specific/generate-file
          expressions
          (append (spelling-code expressions)
                  (and module-forms
                       `((dylan%predefine-modules ',module-forms)))
                  preamble-code
                  (list `(dylan%catch-all-conditions (lambda () ,compiled))))
          out))
       file-name))))

(defun spelling-code (expressions)
  "Code recording the spellings (chapter 15) of the symbols in EXPRESSIONS
that are not simply lower case, so that the compiled file prints them the
same way when it is loaded."
  (let ((pairs '()))
    (labels ((walk (x)
               (cond ((consp x) (walk (car x)) (walk (cdr x)))
                     ((vectorp x) (unless (stringp x) (map nil #'walk x)))
                     ((and x (symbolp x) (not (eq x t)))
                      (let ((spelling (dylan-symbol->string x)))
                        (unless (or (string= spelling
                                             (string-downcase (symbol-name x)))
                                    (assoc x pairs))
                          (push (cons x spelling) pairs)))))))
      (walk expressions))
    (and pairs `((dylan%remember-spellings ',(nreverse pairs))))))

(defun compile-file (input output)
  "Compile the INPUT file of Dylan expressions into the OUTPUT file, in the
module its header names (design note 33), or DYLAN-USER."
  (with-open-file (in input)
    (skip-byte-order-mark in)
    (let ((eof (list 'eof))
          (exprs '())
          (*current-module* *current-module*))
      (let ((module (read-source-header in)))
        (loop for next = (dylan-read in nil eof)
              until (eq next eof)
              do (push next exprs))
        (setf exprs (nreverse exprs))
        ;; The module the header names may be one the file defines.
        (dylan%predefine-modules (top-level-module-forms exprs))
        (in-module (or module 'dylan-user)))
      (apply #'compile-to-file output exprs))))

;;; Compile a list of forms, returning a list of Lisp expressions.
;;; ASSUMPTION: multiple-values?, if not NIL, is to be used only for
;;; compiling the last of the forms.

(defun compile-end-test (end-test module-vars bound-vars really-compile
                         multiple-values? continue)
  "Compile END-TEST, a for or for-each's (test result ...), and call
CONTINUE with the list of their codes and the module variables.  The test
answers one value whatever the context, even with no result forms after
it; the last result form delivers MULTIPLE-VALUES?."
  (if (null end-test)
      (funcall continue '() module-vars)
      (funcall really-compile (car end-test) module-vars bound-vars nil
               (lambda (test-code module-vars)
                 (compile-forms (cdr end-test) module-vars bound-vars
                                really-compile multiple-values?
                                (lambda (result-codes module-vars)
                                  (funcall continue (cons test-code result-codes)
                                           module-vars)))))))

(defun compile-forms (forms module-vars bound-vars really-compile
                      multiple-values? continue)
  (labels ((walk (result forms mod-vars)
             (if (null forms)
                 (funcall continue (reverse result) mod-vars)
                 (funcall really-compile (car forms) mod-vars bound-vars
                          (if (null (cdr forms)) multiple-values? nil)
                          (lambda (compiled mod-vars)
                            (walk (cons compiled result) (cdr forms)
                                  mod-vars))))))
    (walk '() forms module-vars)))

;;; The real compiler.
;;;
;;; Input: E is a form to be compiled
;;;        MODULE-VARS are the module variables already known to exist
;;;        BOUND-VARS are the names of lexically enclosing variables
;;;        MULTIPLE-VALUES? is either NIL, indicating that the current
;;;          expression is being compiled in non-tail position, or has the
;;;          name of an internal variable to be used at runtime to transmit
;;;          the multiple-value returning function along the tail call chain.
;;;        CONTINUE is called with the result of the compilation, and is
;;;          passed the single Lisp form resulting from compiling E and the
;;;          new list of module variables.
;;; Output: always either error exits or tail calls into CONTINUE.

;;; DYLAN%<OBJECT> is the dylan module's <object>, which the compiler
;;; inserts where a program leaves out a parameter's specializer or a
;;; slot's type: whatever the current module calls it, or a local variable
;;; there is named, as in the compiler to C.
(defun really-compile (e module-vars bound-vars multiple-values? continue)
  (let ((binding (and (consp e) (assoc (car e) compilation-functions))))
    (cond
      ((false? e) (funcall continue 'dylan%false module-vars))
      ((eq e 'dylan%<object>) (funcall continue '<object> module-vars))
      ((or (null e) (eq e t) (stringp e) (characterp e) (numberp e))
       (funcall continue e module-vars))
      ;; An extended float's literal, 1.5l0 (chapter 14)
      ((extended-float? e)
       (funcall continue `(quote ,e) module-vars))
      ((or (keyword? e) (and (vectorp e) (not (stringp e))))
       ;; Keywords self-evaluate in Dylan, but not in Lisp
       (funcall continue `(quote ,e) module-vars))
      ((variable-name? e)
       ;; As in Lisp, but the compiler needs to distinguish bound from free.
       ;; A lexical binding wins over a module variable of the same name:
       ;; the Scheme got that for free, because both compiled to the same
       ;; symbol and the lexical one shadowed the global.  Here the module
       ;; variable has a name of its own, so the shadowing is explicit.
       (let* ((name (variable->name e))
              (lexical (name->lexical name))
              (new-mod-vars (add-variable name bound-vars module-vars)))
         (check-not-macro-variable e bound-vars)
         (funcall continue
                  (cond ((member lexical bound-vars)
                         (if (member lexical *unfilled-lexicals*)
                             `(dylan%filled ,lexical ',name)
                             lexical))
                        ((member name new-mod-vars)
                         `(dylan%free-variable-ref
                           ,(name->module-variable name) ',name))
                        (t (name->module-variable name)))
                  new-mod-vars)))
      ((symbolp e) (dylan%error "~a cannot be used as a variable" e))
      (binding
       ;; Assigned, not bound, so that the calls stay tail calls: the
       ;; special form's own check reads *AT-TOP-LEVEL* first thing.
       (let ((top (and (member e *top-level-forms* :test #'eq) t)))
         (setf *at-top-level* top)
         (when (and top (eq (car e) 'begin))
           (loop for f on (cdr e) while (consp f)
                 do (push (car f) *top-level-forms*)))
         (funcall (cdr binding) (cdr e) module-vars bound-vars
                  #'really-compile multiple-values? continue)))
      ((macro-call? e bound-vars)
       (let ((top (member e *top-level-forms* :test #'eq))
             (expansion (expand-macro-call e)))
         (when top (push expansion *top-level-forms*))
         (really-compile expansion module-vars bound-vars
                         multiple-values? continue)))
      ((and (consp e) (null (cdr (cl:last e))))
       (compile-forms e module-vars bound-vars #'really-compile nil
                      (lambda (forms module-vars)
                        (funcall continue
                                 `(dylan%call ,multiple-values? ,@forms)
                                 module-vars))))
      (t (dylan%error "~a is not a Dylan expression" (printed-form e))))))

(defparameter compilation-functions
  '((and            . compile-and-form)
    (begin          . compile-begin-form)
    (bind           . compile-bind-form)
    (bind-exit      . compile-bind-exit-form)
    (bind-methods   . compile-bind-methods-form)
    (case           . compile-case-form)
    (cond           . compile-cond-form)
    (define         . compile-define-form)
    (define-class   . compile-define-class-form)
    (define-for-macros . compile-define-for-macros-form)
    (define-generic-function . compile-define-generic-function-form)
    (define-macro   . compile-define-macro-form)
    (define-method  . compile-define-method-form)
    (define-module  . compile-define-module-form)
    (define-slot    . compile-define-slot-form)
    (define-thread-variable . compile-define-thread-variable-form)
    (dotimes        . compile-dotimes-form)
    (dynamic-bind   . compile-dynamic-bind-form)
    (for            . compile-for-form)
    (for-each       . compile-for-each-form)
    (handler-bind   . compile-handler-bind-form)
    (handler-case   . compile-handler-case-form)
    (if             . compile-if-form)
    (method         . compile-method-form)
    (or             . compile-or-form)
    (quasiquote     . compile-quasiquote-form)
    (unquote        . compile-unquote-form)
    (unquote-splicing . compile-unquote-splicing-form)
    (quote          . compile-quote-form)
    (select         . compile-select-form)
    (set!           . compile-set!-form)
    (setter         . compile-setter-form)
    (unless         . compile-unless-form)
    (until          . compile-until-form)
    (unwind-protect . compile-unwind-protect-form)
    (when           . compile-when-form)
    (while          . compile-while-form)
    (with-lock      . compile-with-lock-form)))

;;; The compiler to C's thread forms (user manual, chapter 16).  There are
;;; no threads here (runtime-extensions.lisp): running one is an error.

(defmacro define-no-thread-form (function name)
  `(defun ,function (forms module-vars bound-vars really-compile
                     multiple-values? continue)
     (declare (ignore forms bound-vars really-compile multiple-values?))
     (funcall continue
              '(dylan%error ,(format nil "~a: threads exist only in compiled programs"
                                     name))
              module-vars)))

(define-no-thread-form compile-with-lock-form "with-lock")
(define-no-thread-form compile-dynamic-bind-form "dynamic-bind")
(define-no-thread-form compile-define-thread-variable-form "define-thread-variable")

(defparameter compiled-sharp-f
  (really-compile dylan%false '() '() nil
                  (lambda (compiled free) (declare (ignore free)) compiled)))

(defun compile-and-form (forms module-vars bound-vars really-compile
                         multiple-values? continue)
  (must-have-syntax forms 0 "and")
  (if (null forms)
      (funcall continue t module-vars)  ; (and) is true
      (compile-forms forms module-vars bound-vars really-compile
                     multiple-values?
                     (lambda (code mod-vars)
                       (funcall continue
                                (cl:reduce (lambda (form rest)
                                          `(if (true? ,form) ,rest dylan%false))
                                        code :from-end t)
                                mod-vars)))))

(defun compile-begin-form (forms module-vars bound-vars really-compile
                           multiple-values? continue)
  (must-have-syntax forms 0 "begin")
  (if (null forms)
      (funcall continue compiled-sharp-f module-vars)
      (compile-forms forms module-vars bound-vars really-compile
                     multiple-values?
                     (lambda (compiled module-vars)
                       (funcall continue `(progn ,@compiled) module-vars)))))

;;; COMPILE-BIND-FORM is in the file comp-class.lisp

(defun compile-bind-exit-form (forms module-vars bound-vars really-compile
                               multiple-values? continue)
  (must-have-syntax forms 1 "bind-exit")
  (let ((var (car forms))
        (forms (cdr forms)))
    (unless (and (list-of-length? var 1) (variable-name? (car var)))
      (syntax-error "bind-exit" "bad exit variable ~a" var))
    (let ((name (variable->lexical (car var))))
      (funcall
       really-compile
       `(begin ,@forms)
       module-vars (cons name bound-vars) multiple-values?
       (lambda (body module-vars)
         (funcall
          continue
          ;; Chapter 8: the exit procedure may be called only while the
          ;; bind-exit is still running.
          `(let ((!bind-exit/live t))
             (unwind-protect
                  (dylan%call/cc
                   (lambda (!bind-exit)
                     ;; The exit's own parameters are named so as not to
                     ;; shadow the multiple-values variable its values go to.
                     (let ((,name
                             (lambda (!exit/multiple-values !exit/next-method
                                      &rest values)
                               (declare (ignore !exit/multiple-values
                                                !exit/next-method))
                               (unless !bind-exit/live
                                 (dylan-call dylan/error
                                             "an exit procedure was called after its bind-exit returned"))
                               (funcall !bind-exit
                                        (dylan%lisp-apply
                                         dylan/values ,multiple-values?
                                         next-method/not-generic
                                         values)))))
                       ,body)))
               (setf !bind-exit/live nil)))
          module-vars))))))

;;; COMPILE-BIND-METHODS-FORM is in the file comp-method.lisp
;;; COMPILE-CASE-FORM is in the file comp-sf.lisp
;;; COMPILE-COND-FORM is in the file comp-sf.lisp

(defun compile-define-form (forms module-vars bound-vars really-compile
                            multiple-values? continue)
  (declare (ignore multiple-values?))   ; No reductions
  (unless (list-of-length? forms 2)
    (dylan%error "define: needs a variable name and a value"))
  (let ((name (car forms))
        (value (cadr forms)))
    (require-variable-name name "define")
    ;; A macro first, as the other definitions and the compiler to C
    ;; check (Bugs10 B17)
    (check-not-macro name "DEFINE")
    (check-not-imported name "DEFINE")
    (funcall really-compile value
             (add-module-variable (variable->name name) nil module-vars)
             bound-vars nil
             (lambda (compiled-value new-module-vars)
               (funcall continue
                        `(progn
                           (dylan%check-not-class
                            ',(name->module-variable (variable->name name))
                            ',name)
                           (dylan%check-assignable
                            ',(name->module-variable (variable->name name))
                            ',name)
                           (dylan%note-redefinition
                            ',(name->module-variable (variable->name name))
                            ',name)
                           (,(name->module-setter name) ,compiled-value)
                           ',name)
                        new-module-vars)))))

;;; COMPILE-DEFINE-CLASS-FORM is in the file comp-class.lisp
;;; COMPILE-DEFINE-GENERIC-FUNCTION-FORM is in the file comp-class.lisp
;;; COMPILE-DEFINE-METHOD-FORM is in the file comp-method.lisp
;;; COMPILE-DEFINE-SLOT-FORM is in the file comp-class.lisp

;;; Macros (an extension, as in the compiler to C: compiler/front/macros.lisp).
;;;
;;;   (define-macro name parameter-list form ...)
;;;   (define-for-macros form ...)
;;;
;;; A macro is a module variable, resolved like any other, whose Lisp name
;;; is in *DYLAN-MACROS* with the Dylan method that expands a call of it.
;;; The method is made when the DEFINE-MACRO is compiled, not when the
;;; compiled code runs, so that the forms compiled after it -- the rest of
;;; the file, when a file is compiled whole -- expand with it; the compiled
;;; code defines it again, so that a compiled file loaded later has it.
;;; Macro bodies and the forms of DEFINE-FOR-MACROS are compiled in the
;;; compile-time environment (COMPILE-TIME-MODULE), apart from the program,
;;; as the compiler to C compiles them.

(defparameter +max-expansions+ 100000)

(defun dylan%define-macro (variable name expander)
  (setf (gethash variable *dylan-macros*) (cons name expander))
  name)

(defun check-not-macro (dylan-variable form-name)
  "Signal if the definition FORM-NAME, being compiled, defines a macro's
name; else note the name as defined."
  (when (symbolp dylan-variable)
    (when (gethash (name->module-variable (variable->name dylan-variable))
                   *dylan-macros*)
      (dylan%error (format nil "~a of ~a: ~a is a macro" (string-downcase form-name)
                           (dylan-symbol->string dylan-variable)
                           (dylan-symbol->string dylan-variable))))
    (note-defined-name dylan-variable)))

(defun note-defined-name (dylan-variable)
  "Note DYLAN-VARIABLE, a name a definition being compiled defines, in
*DEFINED-NAMES*."
  (when (and (symbolp dylan-variable) (variable-name? dylan-variable))
    (setf (gethash (name->module-variable (variable->name dylan-variable))
                   *defined-names*)
          t)))

(defun check-not-macro-variable (dylan-variable bound-vars)
  "A name that is a macro cannot be used as a variable (user manual
chapter 16): referred to, assigned, or named as a slot's getter or
setter -- unless a lexical variable of the name hides the macro.  Worded
as the compiler to C words it."
  (when (and (symbolp dylan-variable)
             (variable-name? dylan-variable)
             (let ((name (variable->name dylan-variable)))
               (and (not (member (name->lexical name) bound-vars))
                    (gethash (name->module-variable name) *dylan-macros*))))
    (dylan%error (format nil "~a is a macro: it cannot be used as a variable"
                         (dylan-symbol->string dylan-variable)))))

(defun macro-call? (e bound-vars)
  "Is E a call of a macro: its operator a name that is a macro in the
current module, and not a lexical variable, which hides the macro?"
  (and (consp e)
       (symbolp (car e))
       (variable-name? (car e))
       (let ((name (variable->name (car e))))
         (and (not (member (name->lexical name) bound-vars))
              (gethash (name->module-variable name) *dylan-macros*)))))

(defun condition-text (condition)
  "The message of CONDITION on one line, without its Error: prefix.  A
call with the wrong number of arguments is worded as a Dylan program's
error is."
  (let ((text (string-trim '(#\Space #\Newline #\Tab) (host-error-text condition))))
    (if (and (> (length text) 7) (string= "Error: " text :end2 7))
        (subseq text 7)
        text)))

(defun host-error-text (condition)
  "The text of the Lisp CONDITION, a call with the wrong number of
arguments worded as a Dylan program's error is."
  (multiple-value-bind (control arguments)
      (if (typep condition 'program-error)
          (implementation-specific/reflect-condition condition)
          (values *reflected-error-tag* nil))
    (if (eq control *reflected-error-tag*)
        (format nil "~a" condition)
        (dylan-format-message control arguments))))

(defun macro-arguments-fit-p (expander count)
  "May the macro EXPANDER, a method, be called with COUNT arguments?  So
that a call with the wrong number is told from an error in the body."
  (and (>= count (method.nrequired expander))
       (or (= count (method.nrequired expander))
           (method.rest? expander)
           (method.keys expander))))

(defun circular-form-p (form)
  "Whether FORM, a macro's expansion, is code that holds itself: a list
met again inside itself, which no compiler could finish with.  Shared
parts that do not hold themselves are not circular, and a quoted datum or
a vector, a constant, is not code (a circular one is an ordinary value
here; the compiler to C refuses it as a constant)."
  (let ((open (make-hash-table :test #'eq))
        (done (make-hash-table :test #'eq)))
    (labels ((enter (x)
               (cond ((gethash x done) nil)
                     ((gethash x open) (return-from circular-form-p t))
                     (t (setf (gethash x open) t))))
             (walk (x)
               (when (and (consp x) (not (eq (car x) 'quote)))
                 ;; The spine a step at a time, each car within it
                 (let ((spine '()))
                   (loop for tail = x then (cdr tail)
                         while (consp tail)
                         do (unless (enter tail) (return))
                            (push tail spine)
                            (walk (car tail)))
                   (dolist (tail spine)
                     (remhash tail open)
                     (setf (gethash tail done) t))))))
      (walk form)
      nil)))

(defun expand-macro-call (e)
  "The expansion of E, a call of a macro: its expander applied to the
argument forms, unevaluated.  An error in the body is reported at the
call, with the macro's name, as the compiler to C reports it."
  (let* ((macro (gethash (name->module-variable (variable->name (car e)))
                         *dylan-macros*))
         (name (dylan-symbol->string (car macro))))
    (unless (null (cdr (cl:last e)))
      (dylan%error (format nil "~a: a call of a macro must be a proper list" name)))
    (when (> (incf *expansions*) +max-expansions+)
      (dylan%error (format nil "macro ~a: macros expanded ~d times in one form -- one never stops?"
                           name +max-expansions+)))
    (unless (macro-arguments-fit-p (cdr macro) (length (cdr e)))
      (dylan%error (format nil "macro ~a: wrong number of arguments in ~a" name
                           (with-output-to-string (s)
                             (let ((*standard-output* s)) (dylan-write e))))))
    ;; A host error in the body is the Dylan error it reflects, which
    ;; the body's own handlers see first (chapter 16: a macro's body is
    ;; ordinary Dylan).  The body runs in the compile-time environment.
    (let ((expansion
            (handler-case (with-compile-time-module
                            (dylan%catch-all-conditions
                             (lambda () (apply (cdr macro) nil next-method/not-generic (cdr e)))))
              (error (condition)
                (dylan%error (format nil "macro ~a: ~a" name (condition-text condition)))))))
      (when (circular-form-p expansion)
        (dylan%error (format nil "macro ~a: its expansion is circular" name)))
      expansion)))

(defmacro with-compile-time-error-prefix ((prefix) &body body)
  "BODY, run while compiling; an error in it is reported with PREFIX, as
the compiler to C reports one: \"define-for-macros: boom\"."
  `(handler-case (dylan%catch-all-conditions (lambda () ,@body))
     (error (condition)
       (dylan%error (format nil "~a: ~a" ,prefix (condition-text condition))))))

(defun compile-define-macro-form (forms module-vars bound-vars really-compile
                                  multiple-values? continue)
  (declare (ignore really-compile multiple-values?))
  (must-have-syntax forms 2 "define-macro")
  (let ((name (car forms))
        (params (cadr forms))
        (body (cddr forms)))
    (check-top-level "define-macro" bound-vars)
    (unless (and (symbolp name) (variable-name? name))
      (dylan%error (format nil "define-macro: ~a is not a name" (printed-form name))))
    (unless (proper-list? params)
      (dylan%error (format nil "define-macro ~a: bad parameter list ~a"
                           (dylan-symbol->string name) (printed-form params))))
    (check-not-imported name "DEFINE-MACRO")
    (let ((variable (name->module-variable (variable->name name))))
      (when (or (and (boundp variable)
                     (not (eq (symbol-value variable) the-unassigned-value)))
                (gethash variable *defined-names*))
        (dylan%error (format nil "define-macro: ~a is defined as a variable too"
                             (dylan-symbol->string name))))
      (let ((code nil))
        (with-compile-time-error-prefix ((format nil "define-macro ~a"
                                                 (dylan-symbol->string name)))
         (with-compile-time-module
          (compile-expression
           `(method ,params ,@body) nil *compile-time-variables*
           (lambda (new-vars preamble output)
             (setf *compile-time-variables*
                   (append new-vars *compile-time-variables*))
             ;; Now, for the forms compiled after this one ...
             (dylan%define-macro variable name
                                 (implementation-specific/eval
                                  (append preamble (list output))))
             ;; ... and again when the compiled code runs.
             (setf code `(progn (dylan%define-macro ',variable ',name ,output)
                                ',name))))))
        (funcall continue code module-vars)))))

(defun compile-define-for-macros-form (forms module-vars bound-vars really-compile
                                       multiple-values? continue)
  (declare (ignore really-compile multiple-values?))
  (check-top-level "define-for-macros" bound-vars)
  ;; Its forms are a list, as the compiler to C checks (Bugs10 C11)
  (must-have-syntax forms 0 "define-for-macros")
  ;; Run now, while compiling, as the compiler to C runs them, and left
  ;; out of the compiled code, as it leaves them out.
  (with-compile-time-error-prefix ("define-for-macros")
    (with-compile-time-module
      (compile-expression
       `(begin ,@forms) nil *compile-time-variables*
       (lambda (new-vars preamble output)
         (setf *compile-time-variables* (append new-vars *compile-time-variables*))
         (implementation-specific/eval (append preamble (list output)))))))
  (funcall continue 'dylan%false module-vars))

(defun compile-dotimes-form (forms module-vars bound-vars really-compile
                             multiple-values? continue)
  (must-have-syntax forms 1 "dotimes")
  (let ((v/c/r (car forms))
        (forms (cdr forms)))
    (unless (and (proper-list? v/c/r) (<= 2 (length v/c/r) 3)
                 (variable-name? (car v/c/r)))
      (syntax-error "dotimes" "bad (var count [result]) ~a" v/c/r))
    (let ((var (car v/c/r))
          (count-form (cadr v/c/r))
          (result (if (consp (cddr v/c/r)) (caddr v/c/r) dylan%false)))
      ;; The count, the result and the body, in the order they are
      ;; written, as the compiler to C expands their macros (Bugs10 B15)
      (let ((name (variable->lexical var)))
        (funcall
         really-compile count-form module-vars bound-vars nil
         (lambda (count-code module-vars)
           ;; As in Common Lisp, the result form sees the variable,
           ;; bound to the number of iterations.
           (funcall
            really-compile result module-vars (cons name bound-vars)
            multiple-values?
            (lambda (result-code module-vars)
              (compile-forms
               forms module-vars (cons name bound-vars) really-compile nil
               (lambda (body-forms module-vars)
                 (funcall continue
                          `(dylan%dotimes ,count-code
                                          (lambda (,name)
                                            (declare (ignorable ,name))
                                            ,result-code)
                                          (lambda (,name) ,@body-forms))
                          module-vars)))))))))))

;;; COMPILE-FOR-FORM is in the file comp-sf.lisp

(defun compile-for-each-form (forms module-vars bound-vars really-compile
                              multiple-values? continue)
  (must-have-syntax forms 2 "for-each")
  (unless (and (proper-list? (car forms)) (car forms)
               (every (lambda (binding)
                        (and (list-of-length? binding 2)
                             (variable-name? (car binding))))
                      (car forms)))
    (syntax-error "for-each" "bad bindings ~a" (car forms)))
  (unless (proper-list? (cadr forms))
    (syntax-error "for-each" "bad end test ~a" (cadr forms)))
  (check-names-once "for-each" (mapcar #'car (car forms)))
  (let ((names (mapcar (lambda (binding) (variable->lexical (car binding)))
                       (car forms)))
        (collections (mapcar #'cadr (car forms)))
        (end-test-and-return-vals (cadr forms))
        (forms (cddr forms)))
    (compile-forms
     collections module-vars bound-vars really-compile nil
     (lambda (compiled-collections module-vars)
       (compile-end-test
        (if (null end-test-and-return-vals)
            (list dylan%false)
            end-test-and-return-vals)
        module-vars (append names bound-vars) really-compile multiple-values?
        (lambda (compiled-et module-vars)
          (compile-forms
           forms module-vars (append names bound-vars) really-compile nil
           (lambda (compiled-forms module-vars)
             (funcall
              continue
              ;; When the end test succeeds, the iteration function answers
              ;; a list holding a thunk for the result forms, which
              ;; DYLAN%FOR-EACH calls.  The thunk's parameter is named so
              ;; as not to shadow the caller's multiple-values variable,
              ;; which the result forms are compiled to deliver to.
              `(dylan%for-each
                (lambda (!for-each/multiple-values !dylan/next-method ,@names)
                  (declare (ignorable !for-each/multiple-values
                                      !dylan/next-method))
                  ,(if (null end-test-and-return-vals)
                       `(progn ,@compiled-forms nil)
                       `(if (true? ,(car compiled-et))
                            (dylan%list
                             (lambda ()
                               ,@(if (null (cdr compiled-et))
                                     (list compiled-sharp-f)
                                     (cdr compiled-et))))
                            (progn ,@compiled-forms nil))))
                ,@compiled-collections)
              module-vars)))))))))

;;; COMPILE-HANDLER-BIND-FORM is in the file comp-exc.lisp
;;; COMPILE-HANDLER-CASE-FORM is in the file comp-exc.lisp

(defun compile-if-form (forms module-vars bound-vars really-compile
                        multiple-values? continue)
  (unless (list-of-length? forms 3)
    (dylan%error "if: needs a test, a consequent and an alternative"))
  (let ((pred (car forms))
        (conseq (cadr forms))
        (alter (caddr forms)))
    (funcall
     really-compile pred module-vars bound-vars nil
     (lambda (c-pred module-vars)
       (funcall
        really-compile conseq module-vars bound-vars multiple-values?
        (lambda (c-conseq module-vars)
          (funcall
           really-compile alter module-vars bound-vars multiple-values?
           (lambda (c-alter module-vars)
             (funcall continue `(if (true? ,c-pred) ,c-conseq ,c-alter)
                      module-vars)))))))))

;;; COMPILE-METHOD-FORM is in the file comp-method.lisp

(defun compile-or-form (forms module-vars bound-vars really-compile
                        multiple-values? continue)
  ;; The first true value, or the value(s) of the last form.
  (must-have-syntax forms 0 "or")
  (compile-forms forms module-vars bound-vars really-compile multiple-values?
                 (lambda (code mod-vars)
                   (funcall continue
                            (if (null code)
                                'dylan%false
                                ;; A fixed name, not a GENSYM, which would
                                ;; not survive being written to a file and
                                ;; read back (COMPILE-FILE); each binding
                                ;; only shadows the enclosing one.
                                (cl:reduce (lambda (form rest)
                                             `(let ((!or-value ,form))
                                                (if (true? !or-value)
                                                    !or-value
                                                    ,rest)))
                                           code :from-end t))
                            mod-vars))))

;;; Backquote.  The template is turned into a skeleton in which each
;;; expression to be evaluated is replaced by a marker holding its index:
;;; (dylan%qq-value i) for ,x, (dylan%qq-splice i) for ,@x as a list
;;; element, and (dylan%qq-tail i) as the last element where ,x is the tail
;;; of a dotted list.  The expressions are compiled in order, and at run
;;; time DYLAN%QUASI fills the markers in, copying only the structure that
;;; contains them.  Nested backquotes are kept as written, their unquotes
;;; evaluated only at the matching depth.

(defun quasi-skeleton (template)
  "Answer the skeleton of TEMPLATE and the list of expressions to evaluate."
  (let ((expressions '())
        (count 0))
    (labels ((note (expression)
               (push expression expressions)
               (prog1 count (incf count)))
             (unquote-form? (x name)
               (and (consp x) (eq (car x) name)
                    (consp (cdr x)) (null (cddr x))))
             (walk (x depth)
               (cond ((unquote-form? x 'unquote)
                      (if (= depth 1)
                          (list 'dylan%qq-value (note (cadr x)))
                          (list 'unquote (walk (cadr x) (- depth 1)))))
                     ((unquote-form? x 'unquote-splicing)
                      (if (= depth 1)
                          (dylan%error "unquote-splicing (,@) not in a list")
                          (list 'unquote-splicing
                                (walk (cadr x) (- depth 1)))))
                     ((unquote-form? x 'quasiquote)
                      (list 'quasiquote (walk (cadr x) (+ depth 1))))
                     ((consp x)
                      (loop with result = '()
                            for tail = x then (cdr tail)
                            do (cond ((null tail) (return (nreverse result)))
                                     ((and (= depth 1)
                                           (unquote-form? tail 'unquote))
                                      ;; `(a . ,b)
                                      (push (list 'dylan%qq-tail
                                                  (note (cadr tail)))
                                            result)
                                      (return (nreverse result)))
                                     ((and (= depth 1)
                                           (unquote-form? tail 'unquote-splicing))
                                      ;; `(a . ,@b)
                                      (dylan%error "unquote-splicing (,@) not in a list"))
                                     ((or (not (consp tail))
                                          (unquote-form? tail 'quasiquote)
                                          (unquote-form? tail 'unquote)
                                          (unquote-form? tail 'unquote-splicing))
                                      ;; A dotted tail, walked whole: a
                                      ;; vector that holds unquotes, a
                                      ;; backquote, or an unquote of a
                                      ;; backquote within (Bugs10 L11)
                                      (return (nreconc result (walk tail depth))))
                                     ((and (= depth 1)
                                           (unquote-form? (car tail)
                                                          'unquote-splicing))
                                      (push (list 'dylan%qq-splice
                                                  (note (cadr (car tail))))
                                            result))
                                     (t (push (walk (car tail) depth)
                                              result)))))
                     ((and (vectorp x) (not (stringp x)))
                      (coerce (walk (coerce x 'list) depth) 'simple-vector))
                     (t x))))
      (let ((skeleton (walk template 1)))
        (values skeleton (nreverse expressions))))))

(defun compile-quasiquote-form (forms module-vars bound-vars really-compile
                                multiple-values? continue)
  (declare (ignore multiple-values?))
  (must-have-syntax forms 1 "quasiquote" t)
  (multiple-value-bind (skeleton expressions) (quasi-skeleton (car forms))
    (if (null expressions)
        (funcall continue `(quote ,skeleton) module-vars)
        (compile-forms expressions module-vars bound-vars really-compile nil
                       (lambda (compiled module-vars)
                         (funcall continue
                                  `(dylan%quasi ',skeleton
                                                (vector ,@compiled))
                                  module-vars))))))

(defun compile-unquote-form (forms module-vars bound-vars really-compile
                             multiple-values? continue)
  (declare (ignore forms module-vars bound-vars really-compile multiple-values?
                   continue))
  (dylan%error "unquote (,) outside a backquote"))

(defun compile-unquote-splicing-form (forms module-vars bound-vars really-compile
                                      multiple-values? continue)
  (declare (ignore forms module-vars bound-vars really-compile multiple-values?
                   continue))
  (dylan%error "unquote-splicing (,@) outside a backquote"))

(defun compile-quote-form (forms module-vars bound-vars really-compile
                           multiple-values? continue)
  (declare (ignore bound-vars really-compile multiple-values?))
  (must-have-syntax forms 1 "quote" t)
  (funcall continue `(quote ,@forms) module-vars))

;;; COMPILE-SELECT-FORM is in the file comp-sf.lisp
;;; COMPILE-SET!-FORM is in the file comp-sf.lisp

(defun compile-setter-form (forms module-vars bound-vars really-compile
                            multiple-values? continue)
  (declare (ignore module-vars bound-vars really-compile
                   multiple-values? continue))
  ;; A well-formed (setter name) is a variable (REALLY-COMPILE)
  (dylan%error "bad setter variable ~a" (printed-form (cons 'setter forms))))

(defun compile-unless-form (forms module-vars bound-vars really-compile
                            multiple-values? continue)
  (must-have-syntax forms 1 "unless")
  (compile-forms forms module-vars bound-vars really-compile
                 (if (null (cdr forms)) nil multiple-values?)
                 (lambda (forms module-vars)
                   (funcall continue
                            `(if (true? ,(car forms))
                                 dylan%false
                                 (progn ,@(if (null (cdr forms))
                                              (list 'dylan%false)
                                              (cdr forms))))
                            module-vars))))

(defun compile-until-form (forms module-vars bound-vars really-compile
                           multiple-values? continue)
  (declare (ignore multiple-values?))
  (must-have-syntax forms 1 "until")
  (compile-forms forms module-vars bound-vars really-compile nil
                 (lambda (forms module-vars)
                   (funcall continue
                            `(dylan%while (lambda () (false? ,(car forms)))
                                          (lambda ()
                                            ,@(if (null (cdr forms))
                                                  (list 'dylan%false)
                                                  (cdr forms))))
                            module-vars))))

(defun compile-unwind-protect-form (forms module-vars bound-vars really-compile
                                    multiple-values? continue)
  (must-have-syntax forms 1 "unwind-protect")
  (funcall
   really-compile (car forms) module-vars bound-vars multiple-values?
   (lambda (c-protect module-vars)
     (funcall
      really-compile `(begin ,@(cdr forms)) module-vars bound-vars nil
      (lambda (c-cleanup module-vars)
        (funcall continue
                 `(dylan%dynamic-wind (lambda () 'done)
                                      (lambda () ,c-protect)
                                      (lambda () ,c-cleanup))
                 module-vars))))))

(defun compile-when-form (forms module-vars bound-vars really-compile
                          multiple-values? continue)
  (must-have-syntax forms 1 "when")
  (compile-forms forms module-vars bound-vars really-compile
                 (if (null (cdr forms)) nil multiple-values?)
                 (lambda (forms module-vars)
                   (funcall continue
                            `(if (true? ,(car forms))
                                 (progn ,@(if (null (cdr forms))
                                              (list 'dylan%false)
                                              (cdr forms)))
                                 dylan%false)
                            module-vars))))

(defun compile-while-form (forms module-vars bound-vars really-compile
                           multiple-values? continue)
  (must-have-syntax forms 1 "while")
  (compile-forms forms module-vars bound-vars really-compile
                 (if (null (cdr forms)) nil multiple-values?)
                 (lambda (forms module-vars)
                   (funcall continue
                            `(dylan%while (lambda () (true? ,(car forms)))
                                          (lambda ()
                                            ,@(if (null (cdr forms))
                                                  (list 'dylan%false)
                                                  (cdr forms))))
                            module-vars))))

(initialize-modules)
