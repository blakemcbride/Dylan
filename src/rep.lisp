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
;;;; An interactive read-eval-print loop for Dylan.
;;;;                                      (was Thomas's src/portable-rep.scm)
;;;;
;;;; Just use the current package and keep a list of known module variables
;;;; in REP-MODULE-VARIABLES.

(in-package #:dylan)

(defvar rep-module-variables '())

(defparameter *dylan-version*
  ;; The first line of ../VERSION, read as the system is loaded (and so
  ;; kept in bin/dylan when make builds it)
  (let ((line (ignore-errors
               (with-open-file (in (make-pathname
                                    :directory (butlast (pathname-directory
                                                         cl-user::*dylan-directory*))
                                    :name "VERSION" :type nil :version nil
                                    :defaults cl-user::*dylan-directory*))
                 (string-trim '(#\Space #\Tab #\Return) (read-line in))))))
    (and line (plusp (length line)) line))
  "The version of this Dylan system, which the read-eval-print loop shows
when it starts; NIL, and none shown, if there is no VERSION file.")

(defvar rep-eof (list 'eof)
  "What DYLAN-READ returns at the end of the input.")

(defun empty-environment! ()
  "Forget the module variables created by previous DYLAN:REP interactions,
and their values: they are read-only no longer, as define-class and
define-generic-function made them, and the macros defined are forgotten
too, so that each name can be defined afresh.  (Every macro is a
program's; the system defines none.)"
  (dolist (name rep-module-variables)
    (unless (member name dylan%predefined-variables)
      (let ((variable (name->module-variable name)))
        (makunbound variable)
        (remhash variable *read-only-variables*))))
  (clrhash *dylan-macros*)
  (clrhash *defined-names*)
  (forget-compile-time-world)
  (reset-program-variables)
  (setf rep-module-variables '()))

(defun batch-error-message (condition &optional stream)
  "The message of CONDITION, an error no handler took, as a compiled
program reports it: a string, or, as far as it is printed through
PRINT-OBJECT, written to STREAM, if given."
  (typecase condition
    (dylan-condition
     (dylan-format-message (dylan-condition-message condition)
                           (dylan-condition-irritants condition)
                           stream))
    (unhandled-dylan-condition
     ;; As display prints it, through its class's print-object
     (if stream
         (progn (dylan-display (unhandled-dylan-condition-object condition) stream) nil)
         (with-output-to-string (s)
           (dylan-display (unhandled-dylan-condition-object condition) s))))
    ;; The Lisp errors that are Dylan's too, as a handler would see them
    ((or program-error arithmetic-error type-error)
     (multiple-value-bind (message irritants)
         (implementation-specific/reflect-condition condition)
       (if (eq message *reflected-error-tag*)
           (princ-to-string condition)
           (dylan-format-message message irritants))))
    (t (princ-to-string condition))))

(defun stack-exhausted-p (condition)
  "Whether CONDITION is the stack exhausted: below the hard limit, or the
error a Dylan handler sees above it (DYLAN%STACK-EXHAUSTED)."
  (or (typep condition 'stack-exhausted)
      (and (typep condition 'dylan-condition)
           (equal (dylan-condition-message condition) "the stack is exhausted")
           (null (dylan-condition-irritants condition)))))

(defun message-cut-short (condition)
  "The message of CONDITION, one of the library's own conditions no handler
took, written straight to a string as far as the stack allows, and \"
...\"; or NIL if it has no message of its own (Bugs09 C3)."
  (multiple-value-bind (control arguments)
      (typecase condition
        ;; An error the library signals with a message and its arguments
        (dylan-condition
         (values (dylan-condition-message condition) (dylan-condition-irritants condition)))
        (unhandled-dylan-condition
         (let ((object (unhandled-dylan-condition-object condition)))
           (and (instance? object) (condition-message-parts object)))))
        (when control
          (let ((out (make-string-output-stream)))
            (block write
              (handler-bind (((or stack-exhausted error)
                               (lambda (e)
                                 (return-from write
                                   (and (stack-exhausted-p e)
                                        (concatenate 'string (get-output-stream-string out)
                                                     " ..."))))))
                (write-format-message control arguments out)
                (get-output-stream-string out)))))))

(defun batch-error-text (condition)
  "BATCH-ERROR-MESSAGE of CONDITION; or, if making it signals an error --
a program's print-object that fails on an object the message names --
that error's, as a compiled program reports the error its report of an
error causes.  The handler runs inside the error, so a report that fails
each time ends as a recursion too deep does.  If making it exhausts the
stack -- an object it names nested too deep -- the message of the
library's own condition written again, as far as the stack allows, and
\" ...\" (MESSAGE-CUT-SHORT), so that the report still names the error
(Bugs09 C3); of any other, such as a program's whose print-object went
too deep, \"the stack is exhausted\", as in a compiled program (Bugs10
B10)."
  (let* ((out (make-string-output-stream))
         (exhausted nil)
         (text (block report
                 (handler-bind ((stack-exhausted
                                  (lambda (e)
                                    (declare (ignore e))
                                    (setf exhausted t)
                                    (return-from report nil)))
                                (error
                                  (lambda (e)
                                    (when (stack-exhausted-p e)
                                      (setf exhausted t)
                                      (return-from report nil))
                                    (return-from report (batch-error-text e)))))
                   (dylan%check-stack)
                   (dylan%check-binding-stack)
                   (let ((text (batch-error-message condition out)))
                     (concatenate 'string (get-output-stream-string out) (or text "")))))))
    ;; Cut short once the stack is back
    (if exhausted
        (or (message-cut-short condition) "the stack is exhausted")
        text)))

(defun end-batch-run (condition hook)
  "The debugger when the loop reads a file (*BATCH*): report CONDITION as
a compiled program reports an unhandled error, and exit with status 1."
  (declare (ignore hook))
  (implementation-specific/end-if-output-failed condition)
  ;; The error may be the standard output's own
  (ignore-errors (finish-output *standard-output*))
  (format *error-output* "~&Dylan error: ~a~%" (batch-error-text condition))
  (finish-output *error-output*)
  #+sbcl (sb-ext:exit :code 1 :abort t)
  #-sbcl (abort))

;;; The transcript writes a value as write does, but no more than
;;; *TRANSCRIPT-LIMIT* characters of it, then " ...": a circular list, which
;;; the program may make and never print, would print forever.  (A compiled
;;; program has no transcript.)

(defparameter *transcript-limit* 100000)

(defparameter *transcript-stack* (* 64 1024 1024)
  "The stack that writing a value for the transcript may use: a printer
that recurs without end is the error \"the stack is exhausted\" before it
fills the heap with what each round makes.")

(defclass limited-output (sb-gray:fundamental-character-output-stream)
  ((target :initarg :target :reader limited-output-target)
   (left :initarg :left :accessor limited-output-left)
   (open :initform t :accessor limited-output-open))
  (:documentation "A stream that writes to TARGET until LEFT characters
are written, then throws to LIMITED-OUTPUT; closed once the value is
written, though a program's print-object may keep it."))

(defmethod sb-gray:stream-write-char ((stream limited-output) char)
  (unless (limited-output-open stream)
    (dylan-call dylan/error
                "write: the stream is closed: the transcript's, for one value it printed"))
  (when (<= (limited-output-left stream) 0)
    (throw 'limited-output nil))
  (decf (limited-output-left stream))
  (write-char char (limited-output-target stream)))

(defmethod sb-gray:stream-line-column ((stream limited-output))
  nil)

(defun write-transcript-value (value)
  "Write VALUE for the transcript.  It is written to a string first: a
printer that signals -- a program's print-object -- leaves none of its
output, the transcript says why instead, and the run goes on, as it does
in a compiled program, which has no transcript to print."
  (let* ((out (make-string-output-stream))
         (whole t)
         (stream (make-instance 'limited-output :target out :left *transcript-limit*))
         (failure
           (unwind-protect
                (handler-case
                    (let ((*stack-guard*
                            (max *stack-guard*
                                 (- (implementation-specific/stack-pointer) *transcript-stack*))))
                      (catch 'limited-output
                        (dylan-write value stream)
                        (return-from write-transcript-value
                          (write-string (get-output-stream-string out))))
                      (setf whole nil)
                      nil)
                  ((or error stack-exhausted) (condition)
                    (batch-error-text condition)))
             (setf (limited-output-open stream) nil))))
    (if failure
        (format t "{the value could not be printed: ~a}" failure)
        (progn
          (write-string (get-output-stream-string out))
          (unless whole (write-string " ..."))))))

(defun print-rep-result (result multiple-values)
  ;; One value, returned through values, prints as any one value: only
  ;; several are numbered.
  (when (and (eq result multiple-values)
             (= (length (aref multiple-values 0)) 1))
    (setf result (first (aref multiple-values 0))))
  (if (eq result multiple-values)
      (progn
        (loop for value in (aref multiple-values 0)
              for count from 1
              do (fresh-line)
                 (format t ";Value[~a]: " count)
                 (write-transcript-value value))
        (terpri))
      (progn
        (fresh-line)
        (write-string ";Value: ")
        (write-transcript-value result)
        (terpri))))

(defun make-result-form (compiled-output)
  `(let* ((!multiple-values (vector '()))
          (!result ,compiled-output))
     (print-rep-result !result !multiple-values)))

(defun rep-command-p (input name)
  "True if INPUT is the command NAME, typed bare or as (NAME)."
  (flet ((named-p (x)
           (and (symbolp x) x (string-equal (symbol-name x) name))))
    (or (named-p input)
        (and (consp input) (null (cdr input)) (named-p (car input))))))

;;; dylan:done leaves the loop; exit leaves Lisp as well -- unless the
;;; program has given the variable exit a value of its own, which (exit)
;;; then calls.

(defun rep-done-p (input)
  (rep-command-p input "DYLAN:DONE"))

(defun rep-exit-p (input)
  (and (consp input) (rep-command-p input "EXIT")
       (let ((variable (name->module-variable (variable->name (car input)))))
         (not (and (boundp variable)
                   (not (eq (symbol-value variable) the-unassigned-value)))))))

;;; (dylan:in-module name) switches the module later input is compiled in.
(defun rep-in-module-p (input)
  (and (consp input)
       (symbolp (car input))
       (car input)
       (string-equal (symbol-name (car input)) "DYLAN:IN-MODULE")))

(defun with-abort-handler (thunk)
  "Call THUNK with a handler for <abort>.  Chapter 13: signalling an
<abort> returns control to the command loop -- here, the next prompt."
  (call-with-escape-continuation
   (lambda (return)
     (dylan%handler-bind
      <abort>
      (make-dylan-callable
       (lambda (condition next-handler)
         (declare (ignore condition next-handler))
         (format t "~&;Aborted~%")
         (funcall return nil)))
      (make-dylan-callable (lambda (condition) (declare (ignore condition)) t))
      "Return to the read-eval-print loop."
      thunk))))

(defun discard-rest-of-line (stream)
  "Read what is left of the line STREAM is in, as far as it has come."
  (loop for c = (read-char-no-hang stream nil nil)
        until (or (null c) (eql c #\Newline))))

(defun rep ()
  "Start a Dylan read-eval-print loop."
  (terpri)
  (when *dylan-version*
    (format t "Dylan version ~a~%" *dylan-version*))
  (write-line "Entering Dylan read-eval-print-loop.")
  (write-line "Leave by typing \"(exit)\"")
  (find-stack)
  (dylan%catch-all-conditions
   (lambda ()
     (loop
       (terpri)
       (write-string "? ")
       (finish-output)
       (let ((input (handler-bind
                        ((error (lambda (c)
                                  ;; At a terminal, what is left of the line
                                  ;; is not read as the next form.  After
                                  ;; the end of the input nothing is left,
                                  ;; and a read would wait for the next line.
                                  (unless (or *batch*
                                              (typep c '(or dylan-end-of-file end-of-file)))
                                    (discard-rest-of-line *standard-input*)))))
                      (dylan-read *standard-input* nil rep-eof))))
         (terpri)
         (cond
           ((or (eq input rep-eof) (rep-done-p input)) (return '|DYLAN:DONE|))
           ((rep-exit-p input)
            (finish-output)
            #+sbcl (sb-ext:exit :code 0)
            #-sbcl (return '|DYLAN:DONE|))
           ((rep-in-module-p input)
            (unless (list-of-length? input 2)
              (dylan%error "dylan:in-module -- one module name expected" input))
            (in-module (cadr input))
            (format t ";Module: ~(~a~)~%" *current-module*))
           (t
             (compile-expression
              input '!multiple-values rep-module-variables
              (lambda (new-vars preamble compiled-output)
                ;; Any error, Dylan's or one only Lisp knows of, can
                ;; return to the loop from the debugger.
                (with-simple-restart (dylan-rep "Return to the Dylan read-eval-print loop.")
                  ;; A program run from a file has no loop to return to:
                  ;; an <abort> no handler takes is an error, as in a
                  ;; compiled program.
                  (funcall (if *batch* #'funcall #'with-abort-handler)
                           (lambda ()
                             (implementation-specific/eval
                              (append preamble
                                      (list (make-result-form compiled-output)))))))
                (setf rep-module-variables
                      (append new-vars rep-module-variables)))))))))))

(format t "~&~%Call DYLAN:REP to start a Dylan read-eval-print loop.~%")
