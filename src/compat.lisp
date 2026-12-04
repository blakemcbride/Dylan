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
;;;; Facilities that the Scheme implementation of Thomas obtained either
;;;; from the portable/ directory (populations, one-dimensional weak
;;;; tables, records, merge sort, dynamic-wind) or from a Scheme
;;;; implementation-specific kit (kits/MIT/mit-specific.scm and friends).
;;;;
;;;; In Common Lisp most of these are either built in or trivial, so this
;;;; single file replaced all of portable/ and all of the kits, which have
;;;; since been removed.
;;;;
;;;; The Scheme records of portable/record.scm are gone entirely: every
;;;; record type here is statically known, so they have become
;;;; DEFSTRUCTs in the files that used to build them at load time.

(in-package #:dylan)

;;;; Truth
;;;
;;; Thomas was developed on MIT CScheme 7.2, in which #F and '() are the
;;; same object.  The Dylan manual says otherwise: #f is the only false
;;; value, and the empty list is true (chapters 3 and 8, footnote 17).  Here
;;; the empty list is Common Lisp's NIL -- Dylan lists are Lisp lists -- and
;;; #f is an object of its own, the value of DYLAN%FALSE.  #t is T.
;;;
;;; So a Dylan value is tested with TRUE?, never by Lisp's own IF, and a
;;; Lisp truth value handed to Dylan is turned into #t or #f with BOOL.
;;; Inside the runtime, Lisp functions that are not seen by Dylan keep
;;; Lisp's NIL as their false.

(defstruct (dylan-false (:constructor %make-dylan-false ())
                        (:predicate nil)
                        (:copier nil)))

(defvar *print-false-for-lisp* nil
  "True while compiled code is written to a file, so that #f is written
as a form that reads back as the same object.")

(defmethod print-object ((object dylan-false) stream)
  (write-string (if *print-false-for-lisp* "#.dylan::dylan%false" "#f")
                stream))

(defvar dylan%false (%make-dylan-false)
  "Dylan's #f.")

(defmethod make-load-form ((object dylan-false) &optional environment)
  (declare (ignore environment))
  'dylan%false)

(declaim (inline true? false? bool))
(defun true? (object)
  "Is the Dylan value OBJECT true -- anything but #f?"
  (not (eq object dylan%false)))
(defun false? (object)
  (eq object dylan%false))
(defun bool (generalized-boolean)
  "Dylan's #t or #f for a Lisp truth value."
  (if generalized-boolean t dylan%false))

(defun or-false (object)
  "OBJECT, or #f for Lisp's NIL -- for a Lisp function answering an object
or NIL for none, where Dylan wants the object or #f."
  (if object object dylan%false))

(defun false->nil (object)
  "NIL for #f, else OBJECT -- for a Dylan value about to be tested by Lisp."
  (if (false? object) nil object))

(defun boolean-function (lisp-predicate)
  "A function answering Dylan's #t or #f where LISP-PREDICATE answers a
Lisp truth value."
  (lambda (&rest arguments) (bool (apply lisp-predicate arguments))))

;;;; Populations
;;;
;;; A population is a collection of objects with the property that an
;;; object which becomes garbage is no longer a member.  They hold the
;;; direct instances and the direct subclasses of a class.  Members are
;;; kept in a weak EQ hash table, each with a serial number, so adding one
;;; costs constant time; mapping runs newest first, as in the Scheme.
;;; Without weak tables (other than SBCL) members are simply never dropped.
;;;
;;; An object known not to be a member yet -- a new instance -- is added
;;; with ADD-NEW-TO-POPULATION!, which skips the table (SBCL locks a weak
;;; table on every access) and pushes (SERIAL . WEAK-POINTER) onto FRESH.
;;; FRESH is cleared of dead entries when it has grown to twice its length
;;; after the last clearing.

(defstruct (population (:constructor %make-population ())
                       (:print-object print-opaque-object))
  (table #+sbcl (make-hash-table :test 'eq :weakness :key :synchronized nil)
         #-sbcl (make-hash-table :test 'eq))
  (serial 0 :type fixnum)
  (fresh '())
  (fresh-count 0 :type fixnum)
  (fresh-limit 1024 :type fixnum))

(defun make-weak-reference (object)
  #+sbcl (sb-ext:make-weak-pointer object)
  #-sbcl object)

(defun weak-reference-value (reference)
  "The object REFERENCE holds, or NIL if it has been collected."
  #+sbcl (values (sb-ext:weak-pointer-value reference))
  #-sbcl reference)

(defun globally-special-p (symbol)
  "True if SYMBOL is proclaimed special (or global), so that binding it
would not make a lexical variable."
  #+sbcl (and (member (sb-int:info :variable :kind symbol) '(:special :global))
              t)
  #-sbcl (boundp symbol))

(defun make-population* ()
  (%make-population))

(defun population-members (population)
  "The live members, newest first.  The list holds them strongly, so none
can vanish while a caller walks it."
  (let ((pairs '()))
    (maphash (lambda (object serial) (push (cons serial object) pairs))
             (population-table population))
    (dolist (entry (population-fresh population))
      (let ((object (weak-reference-value (cdr entry))))
        (when object (push (cons (car entry) object) pairs))))
    (mapcar #'cdr (sort pairs #'> :key #'car))))

(defun add-to-population! (population object)
  (let ((table (population-table population)))
    (unless (nth-value 1 (gethash object table))
      (setf (gethash object table) (incf (population-serial population)))))
  population)

(defun add-new-to-population! (population object)
  "Add OBJECT, which is not a member of POPULATION."
  (push (cons (incf (population-serial population))
              (make-weak-reference object))
        (population-fresh population))
  (when (> (incf (population-fresh-count population))
           (population-fresh-limit population))
    (let ((live (delete-if-not (lambda (entry)
                                 (weak-reference-value (cdr entry)))
                               (population-fresh population))))
      (setf (population-fresh population) live
            (population-fresh-count population) (length live)
            (population-fresh-limit population)
            (max 1024 (* 2 (length live))))))
  population)

(defun remove-from-population! (population object)
  (remhash object (population-table population))
  (when (population-fresh population)
    (setf (population-fresh population)
          (delete-if (lambda (entry)
                       (eq (weak-reference-value (cdr entry)) object))
                     (population-fresh population))
          (population-fresh-count population)
          (length (population-fresh population))))
  population)

(defun map-over-population (population procedure)
  "Collect PROCEDURE's values over the live members, as a list."
  (mapcar procedure (population-members population)))

(defun map-over-population! (population procedure)
  "Apply PROCEDURE to each live member for effect."
  (mapc procedure (population-members population))
  t)

;;;; One-dimensional tables
;;;
;;; The Scheme version keyed weakly off arbitrary objects; generic.scm uses
;;; them to associate parameter lists with methods and data with generic
;;; functions, both of which are closures.  A weak EQ hash table does the
;;; same job.

(defun make-oned-table ()
  #+sbcl (make-hash-table :test 'eq :weakness :key :synchronized nil)
  #-sbcl (make-hash-table :test 'eq))

(defun oned-table/get (table key default)
  (gethash key table default))

(defun oned-table/put! (table key value)
  (setf (gethash key table) value)
  nil)

;;;; Escape continuations
;;;
;;; CALL-WITH-CURRENT-CONTINUATION is needed only for escaping: the
;;; BIND-EXIT and HANDLER-CASE special forms, MEMBER?, and the test
;;; harness.  A CATCH/THROW pair provides exactly that, and it composes
;;; correctly with UNWIND-PROTECT (which is what DYNAMIC-WIND became).

(declaim (ftype function dylan%stale-exit))   ; runtime-internal.lisp

(defvar *exit-in-progress* nil
  "The escape being taken, (TAG . VALUE), while its throw passes the
unwind-protects between, each of which stops it at its own frame to run
its cleanup there (DYLAN%DYNAMIC-WIND).")

(defun call-with-escape-continuation (receiver)
  "Call RECEIVER with an escape procedure, which may be called only while
RECEIVER runs (chapter 8): one called after is the Dylan error that an
exit procedure called after its bind-exit returned gives, whatever the
form or function it escapes from."
  (let ((tag (list '#:escape))
        (live t))
    (unwind-protect
         (multiple-value-prog1
             (catch tag
               (funcall receiver
                        (lambda (&optional value)
                          (unless live (dylan%stale-exit))
                          (escape-to tag value))))
           ;; Arrived, or never taken
           (setf *exit-in-progress* nil))
      (setf live nil))))

(defun escape-to (tag value)
  "Throw VALUE to TAG, noting the escape for the unwind-protects it passes."
  (setf *exit-in-progress* (cons tag value))
  (throw tag value))

(defmacro dynamic-wind (before thunk after)
  "The Scheme DYNAMIC-WIND, restricted to escaping continuations."
  (let ((b (gensym)) (a (gensym)))
    `(let ((,b ,before) (,a ,after))
       (funcall ,b)
       (unwind-protect (funcall ,thunk)
         (funcall ,a)))))

;;;; Numbers
;;;
;;; The arithmetic inherited from Thomas assumes Scheme's exact/inexact
;;; distinction.  Common Lisp's rationals are the exact numbers and its
;;; floats the inexact ones, so the mapping is direct.

(declaim (inline exact? inexact->exact exact->inexact))
(defun exact? (n) (rationalp n))
(defun inexact->exact (n) (if (floatp n) (rational n) n))
(defun exact->inexact (n) (if (rationalp n) (float n 1d0) n))

;;;; Symbols and strings
;;;
;;; MIT Scheme folded symbols to lower case; Common Lisp folds them to
;;; upper case.  All that matters is that the folding be consistent, so
;;; "canonicalize" means "upcase" here.
;;;
;;; Chapter 15: symbols and keywords are not case sensitive, but each
;;; remembers the case it was first entered in, and prints in it.  The
;;; reader and AS record that spelling; DYLAN-SYMBOL->STRING answers it,
;;; or the name in lower case for a symbol Dylan has not seen.

(defun canonicalize-string-for-symbol (string)
  (string-upcase string))

(defvar *symbol-spellings* (make-hash-table :test #'eq))

(defvar *respell-symbol-p* nil
  "NIL, or a function of a symbol already spelled that answers whether a
new spelling replaces it.  The compiler to C reads the whole program before
its macros run, so a spelling it has read may be one that only a later form
writes (compiler/front/front-end.lisp).")

(defun remember-spelling (symbol spelling)
  (when (or (not (gethash symbol *symbol-spellings*))
            (and *respell-symbol-p* (funcall *respell-symbol-p* symbol)))
    (setf (gethash symbol *symbol-spellings*) spelling))
  symbol)

(defun dylan%remember-spellings (pairs)
  "Record the spellings a compiled file's symbols were first entered in."
  (loop for (symbol . spelling) in pairs
        do (remember-spelling symbol spelling)))

(defun dylan-symbol->string (symbol)
  (or (gethash symbol *symbol-spellings*)
      ;; #key, #rest and #next are read as !key, !rest and !next.
      (and (eq (symbol-package symbol) (find-package '#:dylan))
           (cdr (assoc (symbol-name symbol)
                       '(("!KEY" . "#key") ("!REST" . "#rest")
                         ("!NEXT" . "#next"))
                       :test #'string=)))
      (string-downcase (symbol-name symbol))))

;;;; Sorting
;;;
;;; The Scheme SORT was a stable merge sort.  Note that the method
;;; ordering predicate answers true for equally specific methods, so a
;;; merge sort is required: STABLE-SORT is one, and CL:SORT need not be.

(defun scheme-sort (sequence predicate)
  "Non-destructive stable sort, as MIT Scheme's SORT."
  (etypecase sequence
    (list (stable-sort (copy-list sequence) predicate))
    (vector (stable-sort (copy-seq sequence) predicate))))

(defun scheme-sort! (sequence predicate)
  (stable-sort sequence predicate))

;;;; Extended floats
;;;
;;; Chapter 14 has three float classes; Common Lisp, as SBCL has it, two
;;; formats, its LONG-FLOAT being its DOUBLE-FLOAT.  So an <extended-float>
;;; is a double-float in a structure of its own, as in the compiler to C
;;; it is a C double with a class of its own.  The numeric generic
;;; functions take it apart (runtime-extended-float.lisp).

(defstruct (extended-float (:constructor make-extended-float (value))
                           (:predicate extended-float?)
                           (:copier nil))
  (value 0d0 :type double-float))

(defmethod make-load-form ((object extended-float) &optional environment)
  (declare (ignore environment))
  `(make-extended-float ,(extended-float-value object)))

;;;; The Dylan printer
;;;
;;; Thomas printed its values with the host Scheme's WRITE and DISPLAY.  In
;;; Common Lisp that would show NIL, T and :FOO where Dylan wants (), #t
;;; and foo:, so this implementation brings a printer of its own.  It
;;; prints every object as the compiler to C does (runtime/dylan/
;;; 14-printing.dyl), so that a program prints the same in both.
;;;
;;; DYLAN-PRINT writes the predefined forms.  The Dylan-visible printing
;;; functions go through the generic function PRINT-OBJECT, whose method
;;; on <object> calls DYLAN-PRINT, and DYLAN-PRINT then prints the
;;; elements of a collection through PRINT-OBJECT again, so that a
;;; program's own methods are used inside lists too (runtime-printing.lisp).

(defun print-opaque-object (object stream)
  (format stream "#[~(~a~) ~x]"
          (type-of object)
          (logand (sxhash object) #xffffff)))


;;;; Streams
;;;
;;; A Dylan stream (chapter 13 passes them around; the stream functions
;;; themselves are runtime-printing.lisp's) is one of *STANDARD-OUTPUT* and
;;; *STANDARD-ERROR*, which write to whatever Lisp's standard output and
;;; error output are at the time, a string stream, which collects its
;;; characters, or a wrapper around a Lisp stream.

(defstruct (dylan-stream (:constructor %make-dylan-stream (target))
                         (:predicate dylan-stream?)
                         (:print-object print-opaque-object))
  target                                ; :STDOUT, :STDERR, :STRING or a stream
  (output nil)                          ; for :STRING, a string output stream
  (contents "")                         ; for :STRING, the characters so far
  (message-of nil))                     ; for :STRING, the condition whose
                                        ; message print writes to it
                                        ; (CONDITION-PRINT-TEXT)

;;; The standard error is written as a compiled program writes it, to
;;; whatever Lisp's error output is at the time: what the program wrote to
;;; the standard output before goes out first, and each write goes out at
;;; once, as to C's unbuffered stderr, though it end with no newline
;;; (Bugs10 L9).
(defclass standard-error-output (sb-gray:fundamental-character-output-stream) ())

(defmethod sb-gray:stream-write-char ((stream standard-error-output) char)
  (finish-output *standard-output*)
  (write-char char *error-output*)
  (force-output *error-output*)
  char)

(defmethod sb-gray:stream-write-string ((stream standard-error-output) string
                                        &optional (start 0) end)
  (finish-output *standard-output*)
  (write-string string *error-output* :start start :end end)
  (force-output *error-output*)
  string)

(defmethod sb-gray:stream-line-column ((stream standard-error-output))
  (sb-kernel:charpos *error-output*))

(defmethod sb-gray:stream-force-output ((stream standard-error-output))
  (force-output *error-output*))

(defmethod sb-gray:stream-finish-output ((stream standard-error-output))
  (finish-output *error-output*))

(defvar *standard-error-output* (make-instance 'standard-error-output))

(defun dylan-stream-lisp (stream)
  "The Lisp stream that writing to the Dylan STREAM writes to."
  (let ((target (dylan-stream-target stream)))
    (case target
      (:stdout *standard-output*)
      (:stderr *standard-error-output*)
      (:string (or (dylan-stream-output stream)
                   (setf (dylan-stream-output stream)
                         (make-string-output-stream))))
      (t target))))

(defun dylan-stream-string (stream)
  "Everything written to the string stream STREAM so far."
  (let ((output (dylan-stream-output stream)))
    (when output
      (setf (dylan-stream-contents stream)
            (concatenate 'string (dylan-stream-contents stream)
                         (get-output-stream-string output))))
    (copy-seq (dylan-stream-contents stream))))

(defun new-dylan-string (string)
  "A new Dylan string of the characters of STRING: a <byte-string> if every
character's code is below 256, and a <unicode-string> if not, as a
compiled program makes the contents of a string stream (runtime/dylan,
stream-contents) and the name of a symbol."
  (if (every (lambda (c) (< (char-code c) 256)) string)
      (let ((new (make-string (length string))))
        (replace new string)
        new)
      (as-unicode-string string)))

(defun dylan-stream-result (stream)
  "The string the Dylan string stream STREAM holds, for stream-contents and
format #f."
  (new-dylan-string (dylan-stream-string stream)))

(defun dylan-function-name (name)
  "The Dylan name of a generic function the runtime knows as NAME: the
compiler's Lisp names for (SETTER FOO) -- dylan/setter/foo/, or setter/foo/
for the predefined ones -- and for a variable of module M -- foo@m -- are
shown as Dylan writes them, in the case the name was first spelled in
(chapter 15); so is a name (SETTER FOO) as define-generic-function gives
it."
  (labels ((spelled (string)
             ;; The name a symbol named STRING was first spelled as, less
             ;; any @module the compiler added
             (let ((symbol (find-symbol string '#:dylan)))
               (if (and symbol (gethash symbol *symbol-spellings*))
                   (dylan-symbol->string symbol)
                   (let* ((at (position #\@ string))
                          (base (if (and at (plusp at)) (subseq string 0 at) string))
                          (symbol (find-symbol base '#:dylan)))
                     (if symbol
                         (dylan-symbol->string symbol)
                         (string-downcase base)))))))
    (cond ((and (consp name) (eq (car name) 'setter) (symbolp (cadr name)))
           (format nil "(setter ~a)" (dylan-function-name (cadr name))))
          ((not (symbolp name)) name)
          (t
           (let* ((string (symbol-name name))
                  (setter (loop for prefix in '("DYLAN/SETTER/" "SETTER/")
                                when (and (> (length string) (1+ (length prefix)))
                                          (string-equal prefix string
                                                        :end2 (length prefix))
                                          (char= #\/ (char string
                                                           (1- (length string)))))
                                  return (subseq string (length prefix)
                                                 (1- (length string))))))
             (if setter
                 (format nil "(setter ~a)" (spelled setter))
                 (spelled string)))))))


(declaim (special <condition> <simple-error> <simple-warning> <type-error>
                  <range> <table> <sequence> <array> <%general-array>
                  dylan/print-object dylan/initial-state dylan/next-state
                  dylan/current-element dylan/current-key dylan/size))

(defun dylan-class-name (class)
  (dylan-symbol->string (class.debug-name class)))

(defun dylan-print (object &optional (stream *standard-output*) (escape t)
                                     target)
  "Write OBJECT on the Lisp STREAM: as WRITE does if ESCAPE, as DISPLAY
does if not.  TARGET is the Dylan stream PRINT-OBJECT prints on, whose
elements go through PRINT-OBJECT too, or NIL.  They are arguments, not
special variables, whose bindings at each level of a deeply nested list
would exhaust SBCL's binding stack."
  (labels ((out (x) (write-string x stream))
           (rec (x &optional (escape escape))
             ;; An element, through PRINT-OBJECT when printing for it.  A
             ;; collection nested too deep for the stack is the error a
             ;; method nested too deep is (DYLAN%CHECK-STACK).
             (dylan%check-runtime-stack)
             (if target
                 (dylan-call dylan/print-object x target (bool escape))
                 (dylan-print x stream escape)))
           (elements (collection)
             ;; The elements of a collection, separated by spaces: of one
             ;; of the library's own classes as the library reads them,
             ;; not by a program's methods on the iteration protocol
             ;; (Bugs08 B5)
             (loop for state = (library-initial-state collection)
                     then (library-next-state collection state)
                   for first = t then nil
                   while (true? state)
                   do (unless first (write-char #\Space stream))
                      (rec (library-current-element collection state)))))
    (cond
      ((null object) (out "()"))
      ((eq object t) (out "#t"))
      ((false? object) (out "#f"))
      ((keywordp object) (format stream "~a:" (dylan-symbol->string object)))
      ((symbolp object) (out (dylan-symbol->string object)))
      ((stringp object)
       (cond ((not escape) (out object))
             (t
              (write-char #\" stream)
              (loop for ch across object
                    do (when (or (char= ch #\") (char= ch #\\))
                         (write-char #\\ stream))
                       (write-char ch stream))
              (write-char #\" stream))))
      ((characterp object)
       (cond ((not escape) (write-char object stream))
             (t (out "#\\") (out (char-name-or-self object)))))
      ((consp object)
       (write-char #\( stream)
       (loop with first = t
             for tail = object then (cdr tail)
             while (consp tail)
             do (if first (setf first nil) (write-char #\Space stream))
                (rec (car tail))
             finally (unless (null tail)
                       (out " . ")
                       (rec tail)))
       (write-char #\) stream))
      ((and (vectorp object) (not (stringp object)))
       (out "#(")
       (loop for i below (length object)
             do (unless (zerop i) (write-char #\Space stream))
                (rec (aref object i)))
       (write-char #\) stream))
      ((or (floatp object) (extended-float? object))
       (out (dylan-float-string object)))
      ((complexp object)
       (out "#c(")
       (rec (realpart object))
       (write-char #\Space stream)
       (rec (imagpart object))
       (write-char #\) stream))
      ((numberp object) (princ object stream))
      ((class? object)
       (format stream "{the class ~a}" (dylan-class-name object)))
      ((dylan-stream? object) (out "{stream}"))
      ((instance? object)
       (let ((class (instance.class object)))
         (cond
           ;; Chapter 13: a condition prints as its message.
           ((subclass? class <condition>) (out (condition-print-text object target)))
           ;; A program's subclass of <stream> prints as the library's
           ;; streams do, by the print-object method on <stream>.
           ((subclass? class <stream>) (out "{stream}"))
           ((subclass? class <range>)
            (out "{range ")
            (rec (range-start object))
            (out " by ")
            (rec (range-step object))
            (let ((size (range-size object)))
              (when size
                (out " size ")
                (rec size)))
            (write-char #\} stream))
           ((subclass? class <table>)
            (out "{table")
            (loop for state = (library-initial-state object)
                    then (library-next-state object state)
                  while (true? state)
                  do (write-char #\Space stream)
                     (rec (library-current-key object state))
                     (out " => ")
                     (rec (library-current-element object state)))
            (write-char #\} stream))
           ;; Any other sequence, or an array: its class and its elements.
           ;; An array with no storage from the library prints as any
           ;; instance, as in a compiled program.
           ((or (subclass? class <sequence>)
                (and (subclass? class <array>) (not (storage-less-array-p object))))
            ;; The internal class of an array prints as <array>.
            (format stream "{~a" (if (eq class <%general-array>)
                                     "<array>"
                                     (dylan-class-name class)))
            (let ((size (library-size object)))
              (cond ((false? size)
                     (out " ..."))
                    ((plusp size)
                     (write-char #\Space stream)
                     (elements object))))
            (write-char #\} stream))
           (t (format stream "{instance of ~a}" (dylan-class-name class))))))
      ((slot? object)
       ;; As the compiled library prints one: by its getter's name, #f for
       ;; an anonymous getter -- or by the debug-name: add-slot was given
       (format stream "{slot ~a}"
               (let* ((getter (slot.getter object))
                      (shown (slot.shown-name object))
                      (name (and (functionp getter)
                                 (dylan%generic-function? getter)
                                 (generic-function.name getter))))
                 (cond ((and shown (symbolp shown)) (dylan-function-name shown))
                       (shown (format nil "~a" shown))
                       (name (dylan-function-name name))
                       (t "#f")))))
      ((singleton? object)
       (out "{singleton ")
       (rec (singleton.object object) t)
       (write-char #\} stream))
      ;; Generic functions and methods as the manual's examples show them
      ;; (chapters 3, 8, 10 and 11)
      ((and (functionp object) (dylan%generic-function? object))
       (let ((name (generic-function-print-name object)))
         (if name
             (format stream "{the generic function ~a}" name)
             (out "{an anonymous generic function}"))))
      ((functionp object)
       (let ((owner (method-owner object))
             (name (predefined-method-name object)))
         (cond (owner
                (format stream "{a method on ~a}"
                        (or (generic-function-print-name owner)
                            "an anonymous generic function")))
               (name (format stream "{method ~a}" name))
               (t (out "{an anonymous method}")))))
      (t (princ object stream)))
    object))

(defun generic-function-print-name (generic-function)
  "The name a generic function prints with, or NIL if it has none."
  (let ((name (generic-function.name generic-function)))
    (and name (not (false? name)) (dylan-function-name name))))

(defvar *predefined-method-names* nil
  "Each predefined method -> the name of the variable that holds it, made
when first needed.")

(defun predefined-method-name (method)
  "The name of the predefined variable whose value is METHOD, or NIL."
  (unless *predefined-method-names*
    (let ((table (make-hash-table :test 'eq)))
      (loop for (name variable) in (symbol-value 'dylan%lisp-names-of-predefined-names)
            do (when (boundp variable)
                 (let ((value (symbol-value variable)))
                   (when (and (functionp value)
                              (not (dylan%generic-function? value))
                              (not (gethash value table)))
                     (setf (gethash value table) (dylan-function-name name))))))
      (setf *predefined-method-names* table)))
  (gethash method *predefined-method-names*))

(defun message-stream-p (stream condition)
  "Is the Dylan STREAM the one CONDITION-PRINT-TEXT has print write CONDITION's
message to?"
  (and (dylan-stream? stream) (dylan-stream-message-of stream)
       (eq (dylan-stream-message-of stream) condition)))

(defun condition-print-text (condition target)
  "Chapter 13: print of a condition, when not verbose, prints its message,
and a program may define a method for print on its own condition class.
So the text a condition prints as is what print writes, given VERBOSE: #f,
to a string stream that records the condition; print's method for any
object writes CONDITION-MESSAGE there, as does this when TARGET, the
Dylan stream the condition is printed on, is that stream."
  (if (message-stream-p target condition)
      (condition-message condition)
      (let ((stream (%make-dylan-stream :string)))
        (setf (dylan-stream-message-of stream) condition)
        (dylan-call dylan/print condition :stream stream :verbose dylan%false)
        (dylan-stream-string stream))))

(defun condition-message-parts (object)
  "The control string and arguments of the message of OBJECT, one of the
library's own conditions, as two values, or NIL."
  (let ((class (instance.class object)))
    (cond ((or (subclass? class <simple-error>)
               (subclass? class <simple-warning>))
           (values (dylan-call dylan/condition-format-string object)
                   (dylan-call dylan/condition-format-arguments object)))
          ((subclass? class <type-error>)
           (values "~s is not an instance of ~s"
                   (list (dylan-call dylan/type-error-value object)
                         (dylan-call dylan/type-error-expected-type object))))
          ((subclass? class <thread-error>)
           (values "a thread ended with an unhandled condition: ~a"
                   (list (dylan-call dylan/thread-error-condition object))))
          (t nil))))

(defun condition-message (object)
  "The message of a condition, as the compiler's %CONDITION-MESSAGE puts
it together (chapter 13)."
  (multiple-value-bind (control arguments) (condition-message-parts object)
    (if control
        (dylan-format-message control arguments)
        ;; A condition with no message: its class
        (format nil "{instance of ~a}" (dylan-class-name (instance.class object))))))

(defun shortest-float-digits (x)
  "For the positive float X: K and the fewest decimal DIGITS (a string)
such that 0.DIGITS times ten to the K reads back as X, a tie rounded up,
as the compiler to C finds them.  (SBCL's FLONUM-TO-DIGITS gives too
many for a subnormal float.)"
  (let* ((r (rational x))
         (format (if (typep x 'single-float) 'single-float 'double-float))
         (e10 (floor (log (coerce x 'double-float) 10d0))))
    ;; E10, the exponent of R's first digit: 10^E10 <= R < 10^(E10+1)
    (loop while (> (expt 10 e10) r) do (decf e10))
    (loop while (<= (expt 10 (1+ e10)) r) do (incf e10))
    (loop for p from 1 to 17
          do (let* ((unit (expt 10 (- e10 (1- p))))
                    (digits (floor (+ (/ r unit) 1/2)))
                    (k (1+ e10)))
               (when (>= digits (expt 10 p)) ; 9.99 became 10.0
                 (setf digits (/ digits 10) k (1+ k)))
               (when (= (coerce (* digits (expt 10 (- k p))) format) x)
                 (return-from shortest-float-digits
                   (values k (string-right-trim "0" (princ-to-string digits)))))))
    #+sbcl (sb-impl::flonum-to-digits x)))

(defun dylan-float-string (x)
  "A float as the compiler to C prints one: the fewest digits that read
back as X, in fixed notation when its magnitude is at least 1e-5 and below
1e16 (or it is zero), else with an exponent; a single-float ends with s
and its exponent (1.5s0), a double-float -- the default format, as when
reading -- with e and its exponent only when it has one (9.0, 1.0e20)."
  (cond
    ((extended-float? x)
     (let ((string (dylan-float-string (extended-float-value x))))
       ;; As a double prints, with l and its exponent (1.5l0)
       (let ((e (position #\e string)))
         (cond ((not (find #\. string)) string) ; +nan, +infinity
               (e (concatenate 'string (subseq string 0 e) "l" (subseq string (1+ e))))
               (t (concatenate 'string string "l0"))))))
    #+sbcl
    ((sb-ext:float-nan-p x) "+nan")
    #+sbcl
    ((sb-ext:float-infinity-p x) (if (plusp x) "+infinity" "-infinity"))
    (t
     (let* ((single (typep x 'single-float))
            (magnitude (abs (coerce x 'double-float)))
            (fixed (or (zerop x) (and (>= magnitude 1d-5) (< magnitude 1d16))))
            (exponent 0)
            (body
              (if (zerop x)
                  "0.0"
                  (multiple-value-bind (k digits)
                      #+sbcl (if (< (abs x) (if single
                                               least-positive-normalized-single-float
                                               least-positive-normalized-double-float))
                                 (shortest-float-digits (abs x))
                                 (sb-impl::flonum-to-digits (abs x)))
                      #-sbcl (let ((s (string-trim "0" (remove #\. (format nil "~,,,,,,'eE" (abs x))))))
                               (values 1 s))
                    (let ((n (length digits)))
                      (cond ((not fixed)
                             (setf exponent (1- k))
                             (format nil "~a.~a" (char digits 0)
                                     (if (> n 1) (subseq digits 1) "0")))
                            ((<= k 0)
                             (format nil "0.~a~a"
                                     (make-string (- k) :initial-element #\0)
                                     digits))
                            ((>= k n)
                             (format nil "~a~a.0" digits
                                     (make-string (- k n) :initial-element #\0)))
                            (t (format nil "~a.~a" (subseq digits 0 k)
                                       (subseq digits k)))))))))
       (format nil "~:[~;-~]~a~a" (minusp (float-sign x)) body
               (cond (single (format nil "s~d" exponent))
                     ((not fixed) (format nil "e~d" exponent))
                     (t "")))))))

(defun char-name-or-self (ch)
  "The name the compiler to C prints a character by, or the character."
  (case ch
    (#\Space "space")
    (#\Newline "newline")
    (#\Tab "tab")
    (#\Return "return")
    (#\Page "page")
    (#\Nul "null")
    (#\Rubout "rubout")
    (#\Backspace "backspace")
    (#\Esc "escape")
    (t (string ch))))

(defun dylan-print-object (object stream escape)
  "Print OBJECT on the Lisp STREAM through the generic function
PRINT-OBJECT, as the Dylan printing functions do."
  (if (and (boundp 'dylan/print-object) dylan/print-object)
      (dylan-call dylan/print-object object (%make-dylan-stream stream)
                  (bool escape))
      (dylan-print object stream escape))
  object)

(defun dylan-write (object &optional (stream *standard-output*))
  (dylan-print-object object stream t))

(defun dylan-display (object &optional (stream *standard-output*))
  (dylan-print-object object stream nil))

(defun dylan-newline (&optional (stream *standard-output*))
  (terpri stream)
  dylan%false)

(defvar *dylan-pprint-dispatch*
  (let ((table (copy-pprint-dispatch nil)))
    ;; So that the pretty printer, which does the line breaking, still
    ;; renders Dylan's own notation for these four.
    (set-pprint-dispatch 'null
                         (lambda (s x) (declare (ignore x))
                           (write-string "()" s))
                         2 table)
    (set-pprint-dispatch 'dylan-false
                         (lambda (s x) (declare (ignore x))
                           (write-string "#f" s))
                         2 table)
    (set-pprint-dispatch '(eql t)
                         (lambda (s x) (declare (ignore x))
                           (write-string "#t" s))
                         2 table)
    (set-pprint-dispatch 'keyword
                         (lambda (s x)
                           (write-string (dylan-symbol->string x) s)
                           (write-char #\: s))
                         2 table)
    (set-pprint-dispatch 'symbol
                         (lambda (s x)
                           (write-string (dylan-symbol->string x) s))
                         1 table)
    ;; Every other object but a list or a vector -- a string, a float, an
    ;; instance -- as Dylan's printer writes it.
    (set-pprint-dispatch '(not (or cons (and vector (not string))))
                         (lambda (s x)
                           (let ((*print-pretty* nil)) (dylan-write x s)))
                         0 table)
    table)
  "A pretty-print dispatch table that lays out Dylan code the way Dylan
writes it.")

(defmacro with-dylan-pretty-printer ((table) &body body)
  `(let ((*print-case* :downcase)
         (*print-right-margin* 79)
         (*print-readably* nil)
         (*print-pprint-dispatch* ,table)
         (*print-pretty* t))
     ,@body))

(defun pp (object &optional (stream *standard-output*))
  "Pretty print, for the compiler's file output and for echoing input in
the test harness: on a new line, which it does not end."
  (with-dylan-pretty-printer (*dylan-pprint-dispatch*)
    (pprint object stream))
  object)

;;;; The Dylan reader
;;;
;;; Dylan programs are read with the host reader.  The Scheme could do that
;;; directly; Common Lisp's reader cannot, because a colon is a
;;; package marker whose constituent trait no readtable may change, and
;;; Dylan writes its keywords with a trailing colon (foo:).  Nor does
;;; Common Lisp know #t and #f.  So this file provides a reader.
;;;
;;; The surface syntax is small: lists (dotted lists included), the quote
;;; mark, strings, characters, vectors, #t and #f, numbers, symbols,
;;; keywords, and semicolon comments.  Dylan's foo: is read as the Common
;;; Lisp keyword :FOO; every other identifier is interned in this package
;;; with its case folded up, which is what the Lisp reader would have done.

(defun whitespace-char-p (ch)
  (member ch '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun dylan-delimiter-char-p (ch)
  (or (null ch)
      (whitespace-char-p ch)
      (member ch '(#\( #\) #\" #\; #\' #\` #\,))))

(defun skip-dylan-whitespace (stream)
  "Skip whitespace and comments; return the next character without
consuming it, or NIL at end of file."
  (loop for ch = (peek-char nil stream nil nil)
        do (cond ((null ch) (return nil))
                 ((whitespace-char-p ch) (read-char stream))
                 ((char= ch #\;)
                  (loop for c = (read-char stream nil nil)
                        until (or (null c) (char= c #\Newline))))
                 ((and (char= ch #\#) (eql (peek-dylan-second-char stream) #\|))
                  (read-char stream) (read-char stream)
                  (skip-dylan-block-comment stream))
                 (t (return ch)))))

;;; Strings.  A <byte-string> is a simple Lisp string; a <unicode-string>,
;;; one that is not simple, so that GET-TYPE can tell them apart.  As in
;;; the compiler to C, a string constant with a character above code 255
;;; is a <unicode-string>.

(defun make-unicode-string (size &optional (fill #\Space))
  (make-array size :element-type 'character :initial-element fill
                   :adjustable t))

(defun unicode-string? (object)
  (and (stringp object) (not (simple-string-p object))))

(defun as-unicode-string (string)
  "A new <unicode-string> of the characters of STRING."
  ;; Not REPLACE's value, which may be the new string's simple data vector
  (let ((new (make-unicode-string (length string))))
    (replace new string)
    new))

(defun read-dylan-string (stream)
  (let ((string (read-dylan-string-characters stream)))
    (if (some (lambda (ch) (> (char-code ch) 255)) string)
        (as-unicode-string string)
        string)))

;;; The end of the input met inside a form.  The read-eval-print loop
;;; reads no further after it (rep.lisp).
(define-condition dylan-end-of-file (simple-error) ())

(defun read-dylan-string-characters (stream)
  (read-char stream)                    ; the opening quote
  (with-output-to-string (out)
    (loop for ch = (read-char stream nil nil)
          do (cond ((null ch)
                    (error 'dylan-end-of-file
                           :format-control "End of file inside a Dylan string constant."))
                   ((char= ch #\") (return))
                   ((char= ch #\\)
                    (let ((next (read-char stream nil nil)))
                      (when (null next)
                        (error 'dylan-end-of-file
                               :format-control "End of file inside a Dylan string constant."))
                      ;; Chapter 3: a backslash quotes the next character.
                      (write-char next out)))
                   (t (write-char ch out))))))

(defun read-dylan-character (stream)
  "Read what follows #\\ -- either a single character or a character name."
  (let ((first (read-char stream nil nil)))
    (when (null first) (error "End of file after #\\ in Dylan input."))
    (if (and (alpha-char-p first)
             (not (dylan-delimiter-char-p (peek-char nil stream nil nil))))
        (let ((name (with-output-to-string (out)
                      (write-char first out)
                      (loop for ch = (peek-char nil stream nil nil)
                            until (dylan-delimiter-char-p ch)
                            do (write-char (read-char stream) out)))))
          (or (name-char name)
              (error "Unknown character name #\\~a in Dylan input." name)))
        first)))

(defun dylan-token-number (token)
  "The number TOKEN denotes, or NIL if it does not denote one.  The
exponent markers are Common Lisp's: e and d make a <double-float>, s and
f a <single-float>, and l, Common Lisp's long-float, an <extended-float>,
so that an extended float printed and read again is itself."
  (let* ((n (length token))
         (i (if (and (plusp n) (member (char token 0) '(#\+ #\-))) 1 0))
         (digits 0) (dots 0) (slashes 0) (exponents 0) (extended nil))
    (when (>= i n) (return-from dylan-token-number nil))
    (loop while (< i n)
          for ch = (char token i)
          do (cond ((digit-char-p ch) (incf digits) (incf i))
                   ((char= ch #\.) (incf dots) (incf i))
                   ((char= ch #\/) (incf slashes) (incf i))
                   ((and (member ch '(#\e #\E #\s #\S #\f #\F #\d #\D #\l #\L))
                         (plusp digits)
                         (< (+ i 1) n))
                    (incf exponents)
                    (when (char-equal ch #\l) (setf extended t))
                    (incf i)
                    (when (member (char token i) '(#\+ #\-)) (incf i)))
                   (t (return-from dylan-token-number nil))))
    (when (or (zerop digits) (> dots 1) (> slashes 1) (> exponents 1)
              (and (plusp slashes) (or (plusp dots) (plusp exponents))))
      (return-from dylan-token-number nil))
    (let ((*read-base* 10)
          (*read-default-float-format* 'double-float)
          (*readtable* (copy-readtable nil)))
      ;; A token with a number's form whose number cannot be made -- a
      ;; float out of its format's range, a ratio with a zero denominator
      ;; -- is an error, not a symbol (chapter 3: a symbol does not
      ;; indicate a number).
      (multiple-value-bind (value end)
          (handler-case (read-from-string token nil nil)
            (reader-error ()
              (error "Bad number in Dylan input: ~a" token)))
        (and (numberp value) (eql end n)
             (if extended
                 (make-extended-float (coerce value 'double-float))
                 value))))))

(defun dylan-token-object (token)
  (or (dylan-token-number token)
      (let ((n (length token)))
        (if (and (> n 1) (char= #\: (char token (1- n))))
            (let ((name (subseq token 0 (1- n))))
              (remember-spelling
               (intern (canonicalize-string-for-symbol name) :keyword)
               name))
            (remember-spelling
             (dylan-user-symbol (canonicalize-string-for-symbol token))
             token)))))

(defun dylan-symbol (name)
  "The Dylan symbol named NAME (already canonicalized).  T and NIL are
ordinary symbols in Dylan, but in this package they would be Common Lisp's
T and NIL -- #t and #f -- so they get lower-case names of their own."
  (if (member name '("T" "NIL") :test #'string=)
      (intern (string-downcase name) :dylan)
      (intern name :dylan)))

;;; The compiler names its own variables !X, DYLAN/X, DYLAN%X and X@MODULE.
;;; So that a Dylan program may use any name, a symbol it writes that looks
;;; like one of those is a different symbol here, its name prefixed with
;;; %%; so is one already beginning with %%, which keeps the mapping one
;;; to one.  The symbol still prints as written (chapter 15).

(defun dylan-spelled-name (symbol)
  "The name, canonicalized, a program spells SYMBOL with: the inverse of
DYLAN-USER-SYMBOL, for a prefix put before it."
  (let ((name (symbol-name symbol)))
    (cond ((and (>= (length name) 2) (string= "%%" name :end2 2)) (subseq name 2))
          ((member name '("t" "nil") :test #'string=) (string-upcase name))
          (t name))))

(defun dylan-user-symbol (name)
  "The Dylan symbol a program means by NAME (already canonicalized): for
#KEY, #REST and #NEXT, the symbol the reader gives for those words."
  (dylan-symbol
   (if (or (string= name "#KEY") (string= name "#REST") (string= name "#NEXT"))
       (concatenate 'string "!" (subseq name 1))
   (if (or (and (> (length name) 0) (char= (char name 0) #\!))
           (and (>= (length name) 6)
                (or (string= "DYLAN/" name :end2 6)
                    (string= "DYLAN%" name :end2 6)))
           (and (>= (length name) 2) (string= "%%" name :end2 2))
           (find #\@ name))
       (concatenate 'string "%%" name)
       name))))

(defun read-dylan-token (stream)
  (let ((token (with-output-to-string (out)
                 (loop for ch = (peek-char nil stream nil nil)
                       until (dylan-delimiter-char-p ch)
                       do (write-char (read-char stream) out)))))
    (when (zerop (length token))
      (error "Unexpected character ~s in Dylan input."
             (peek-char nil stream nil nil)))
    (dylan-token-object token)))

;;; SBCL's fd-streams cannot take back a character once a PEEK-CHAR or
;;; LISTEN after it has met the end of a pipe that held more before it, as
;;; PEEK-DYLAN-SECOND-CHAR does at a # or . that ends the input.  bin/dylan
;;; reads its standard input through a PUSHBACK-STREAM, which keeps the
;;; characters taken back itself.
(defclass pushback-stream (sb-gray:fundamental-character-input-stream)
  ((source :initarg :source :reader pushback-stream-source)
   (pending :initform '() :accessor pushback-stream-pending)))

(defun make-pushback-stream (source)
  (make-instance 'pushback-stream :source source))

(defmethod sb-gray:stream-read-char ((s pushback-stream))
  (if (pushback-stream-pending s)
      (pop (pushback-stream-pending s))
      (read-char (pushback-stream-source s) nil :eof)))

(defmethod sb-gray:stream-unread-char ((s pushback-stream) char)
  (push char (pushback-stream-pending s))
  nil)

(defmethod sb-gray:stream-read-char-no-hang ((s pushback-stream))
  (if (pushback-stream-pending s)
      (pop (pushback-stream-pending s))
      (read-char-no-hang (pushback-stream-source s) nil :eof)))

(defmethod sb-gray:stream-listen ((s pushback-stream))
  (or (and (pushback-stream-pending s) t)
      (listen (pushback-stream-source s))))

(defmethod sb-gray:stream-clear-input ((s pushback-stream))
  (setf (pushback-stream-pending s) '())
  (clear-input (pushback-stream-source s)))

(defun peek-dylan-second-char (stream)
  "The character after the one PEEK-CHAR would return, or NIL."
  (let ((first (read-char stream nil nil)))
    (if (null first)
        nil
        (let ((second (peek-char nil stream nil nil)))
          (unread-char first stream)
          second))))

(defun read-dylan-list (stream close)
  "Read the elements of a list, up to and including CLOSE.  A lone dot
introduces the tail of a dotted list."
  (let ((head '()) (tail nil))
    (loop
      (let ((ch (skip-dylan-whitespace stream)))
        (cond
          ((null ch) (error 'dylan-end-of-file
                            :format-control "End of file inside a Dylan list."))
          ((char= ch close) (read-char stream) (return head))
          ((and (char= ch #\.)
                (dylan-delimiter-char-p (peek-dylan-second-char stream)))
           (read-char stream)
           (unless tail (error "Misplaced dot in a Dylan list."))
           (setf (cdr tail) (read-dylan-object stream))
           (let ((next (skip-dylan-whitespace stream)))
             (unless (and next (char= next close))
               (error "Malformed dotted list in Dylan input."))
             (read-char stream)
             (return head)))
          (t (let ((cell (list (read-dylan-object stream))))
               (if tail (setf (cdr tail) cell) (setf head cell))
               (setf tail cell))))))))

(defun read-dylan-token-string (stream)
  (with-output-to-string (out)
    (loop for ch = (peek-char nil stream nil nil)
          until (dylan-delimiter-char-p ch)
          do (write-char (read-char stream) out))))

(defun skip-dylan-block-comment (stream)
  "Skip the rest of a #| ... |# comment, which may nest (chapter 3)."
  (loop with depth = 1
        for ch = (read-char stream nil nil)
        do (cond ((null ch) (error 'dylan-end-of-file
                                   :format-control "End of file inside a #| comment."))
                 ((and (char= ch #\|) (eql (peek-char nil stream nil nil) #\#))
                  (read-char stream)
                  (when (zerop (decf depth)) (return)))
                 ((and (char= ch #\#) (eql (peek-char nil stream nil nil) #\|))
                  (read-char stream)
                  (incf depth)))))

(defun read-dylan-radix-number (stream radix)
  (let* ((token (read-dylan-token-string stream))
         (value (let ((*read-base* radix)
                      (*readtable* (copy-readtable nil)))
                  (and (every (lambda (ch)
                                (or (digit-char-p ch radix)
                                    (member ch '(#\+ #\- #\/))))
                              token)
                       (ignore-errors (read-from-string token))))))
    (if (rationalp value)
        value
        (error "Bad radix ~a number in Dylan input: ~a" radix token))))

(defun read-dylan-sharp (stream)
  (read-char stream)                    ; the #
  (let ((ch (read-char stream nil nil)))
    (case ch
      ((nil) (error "End of file after # in Dylan input."))
      ((#\\) (read-dylan-character stream))
      ((#\() (coerce (read-dylan-list stream #\)) 'simple-vector))
      ((#\x #\X) (read-dylan-radix-number stream 16))
      ((#\o #\O) (read-dylan-radix-number stream 8))
      ((#\b #\B) (read-dylan-radix-number stream 2))
      ((#\c #\C)
       ;; A complex number, written as Common Lisp writes one: #c(1 2).
       (unless (eql (read-char stream nil nil) #\()
         (error "Bad #c syntax in Dylan input."))
       (let ((parts (read-dylan-list stream #\))))
         (unless (and (= (length parts) 2) (every #'realp parts))
           (error "Bad #c syntax in Dylan input."))
         (complex (first parts) (second parts))))
      (t
       ;; #t, #f, and the parameter-list tokens #key, #rest and #next
       ;; (chapter 3), which are read as the !key, !rest and !next that
       ;; the compiler uses for them.
       (let ((name (concatenate 'string (string ch)
                                (read-dylan-token-string stream))))
         (cond ((string-equal name "t") t)
               ((string-equal name "f") dylan%false)
               ((member name '("key" "rest" "next") :test #'string-equal)
                (dylan-symbol (canonicalize-string-for-symbol
                               (concatenate 'string "!" name))))
               (t (error "Unknown # syntax #~a in Dylan input." name))))))))

(defvar *dylan-source-positions* nil
  "When an EQ hash table, the reader records in it the stream position at
which each list, vector and string it reads began.  The Dylan-to-C
compiler uses this to report errors by file and line, and to make each
literal its own object, as reading it here does.")

(defun read-dylan-object (stream)
  (if *dylan-source-positions*
      (let* ((ch (skip-dylan-whitespace stream))
             (start (and ch (file-position stream)))
             (object (read-dylan-object-1 stream)))
        (when (and start (or (consp object) (vectorp object)))
          (setf (gethash object *dylan-source-positions*) start))
        object)
      (read-dylan-object-1 stream)))

(defun read-dylan-object-1 (stream)
  (let ((ch (skip-dylan-whitespace stream)))
    (cond ((null ch) (error "End of file in Dylan input."))
          ((char= ch #\() (read-char stream) (read-dylan-list stream #\)))
          ;; Read, so that the next read does not find it again
          ((char= ch #\)) (read-char stream)
                          (error "Unbalanced close parenthesis in Dylan input."))
          ((char= ch #\") (read-dylan-string stream))
          ((char= ch #\') (read-char stream)
                          (list 'quote (read-dylan-object stream)))
          ;; Backquote (chapter 3): `x, ,x and ,@x read as (quasiquote x),
          ;; (unquote x) and (unquote-splicing x).
          ((char= ch #\`) (read-char stream)
                          (list 'quasiquote (read-dylan-object stream)))
          ((char= ch #\,) (read-char stream)
                          (if (eql (peek-char nil stream nil nil) #\@)
                              (progn (read-char stream)
                                     (list 'unquote-splicing
                                           (read-dylan-object stream)))
                              (list 'unquote (read-dylan-object stream))))
          ((char= ch #\#) (read-dylan-sharp stream))
          (t (read-dylan-token stream)))))

;;; A UTF-8 byte-order mark, U+FEFF, which Windows editors write, is
;;; skipped at the start of a source file, before its header, as most
;;; readers of UTF-8 source skip it; the compiler to C skips it too
;;; (READ-FILE-TEXT).  Anywhere else it is a constituent (Bugs10 B18).
(defconstant +byte-order-mark+ (code-char #xFEFF))

(defun skip-byte-order-mark (stream)
  "Read past a byte-order mark at the start of STREAM, a source file's."
  (when (eql (peek-char nil stream nil nil) +byte-order-mark+)
    (read-char stream)))

(defun dylan-read (&optional (stream *standard-input*) (eof-error-p t) eof-value)
  "Read one Dylan expression."
  (let ((ch (skip-dylan-whitespace stream)))
    (cond (ch (read-dylan-object stream))
          (eof-error-p (error "End of file during DYLAN-READ."))
          (t eof-value))))

;;;; Conditions
;;;
;;; The Scheme kits reflected the host condition system into Dylan's; here
;;; the host is Common Lisp.  DYLAN-CONDITION carries a message and a list
;;; of irritants, exactly as MIT Scheme's simple errors did.

;;; An error message is a format string and its arguments (chapter 13's
;;; <simple-error>; the manual's examples use Common Lisp's directives),
;;; put together as the compiler's %FORMAT-MESSAGE does: ~A and ~D print
;;; an argument plain, ~S escaped, ~% and ~& a newline and ~~ a tilde; any
;;; other directive is left as it is, a directive with no argument left
;;; prints nothing, and arguments no directive consumes follow the message,
;;; each after a space, as the runtime's own MIT-style error calls
;;; (message, then irritants) expect.

(defun double-tildes (string)
  "STRING with each ~ doubled, so that, as a format string, it stands for
itself."
  (with-output-to-string (out)
    (loop for c across string
          do (write-char c out)
             (when (char= c #\~) (write-char #\~ out)))))

(declaim (ftype function iterate->list))   ; runtime-collections-iterate.lisp
(declaim (ftype function check-as-bounded check-range-bounded)) ; runtime-collections-iterate.lisp

(defun dylan-format-message (control arguments &optional stream)
  "CONTROL with ARGUMENTS as a condition's message: ~a and ~d an argument
as display writes it, ~s as write does, through PRINT-OBJECT, as the
compiler's %message-text does.  Written to STREAM, if given; else
answered as a string."
  (if stream
      (progn (write-format-message control arguments stream) nil)
      (with-output-to-string (out)
        (write-format-message control arguments out))))

(defun string-object-p (x)
  "Whether X is a string: the library's, or an instance of a program's
subclass of <string>, which a string is required to be no less than the
library's own, as in a compiled program (Bugs10 B4)."
  (or (stringp x) (subclass? (get-type x) <string>)))

(defun string-text (x)
  "X if it is a Lisp string; a program's string as a Lisp string of its
characters, read by its iteration protocol, as the compiled library reads
one; else NIL."
  (cond ((stringp x) x)
        ((string-object-p x) (coerce (iterate->list #'identity x) 'string))))

(defun write-format-message (control arguments out)
  "Write CONTROL with ARGUMENTS to OUT, as DYLAN-FORMAT-MESSAGE answers it."
  (flet ((put (object escape out)
           (dylan-print-object object out escape)))
    (let ((control (or (string-text control) control)))
      (let ((args arguments))
        (if (not (stringp control))
            (put control nil out)
            (let ((n (length control))
                  (i 0))
              (loop while (< i n)
                    do (let ((ch (char control i)))
                         (if (and (char= ch #\~) (< (1+ i) n))
                             (let ((directive (char-downcase (char control (1+ i)))))
                               (case directive
                                 ((#\a #\d) (when args (put (pop args) nil out)))
                                 ((#\s) (when args (put (pop args) t out)))
                                 ((#\% #\&) (terpri out))
                                 ((#\~) (write-char #\~ out))
                                 (t (write-char ch out)
                                  (write-char (char control (1+ i)) out)))
                               (incf i 2))
                             (progn (write-char ch out) (incf i)))))))
        ;; The arguments left, by the iteration protocol, as the compiled
        ;; library's for-each walks them: what is not a collection has no
        ;; initial-state.
        (dolist (arg (if (listp args) args (iterate->list #'identity args)))
          (write-char #\Space out)
          (put arg nil out))))))

(define-condition dylan-condition (error)
  ((offered :initarg :offered :initform nil :reader offered-to-dylan-p)
   (message :initarg :message :initform "" :reader dylan-condition-message)
   (irritants :initarg :irritants :initform '()
              :reader dylan-condition-irritants))
  (:report (lambda (condition stream)
             (write-string "Error: " stream)
             (write-string (dylan-format-message
                            (dylan-condition-message condition)
                            (dylan-condition-irritants condition))
                           stream))))

(define-condition unhandled-dylan-condition (error)
  ((offered :initarg :offered :initform t :reader offered-to-dylan-p)
   (dylan-condition :initarg :dylan-condition :reader unhandled-dylan-condition-object))
  (:report (lambda (condition stream)
             (write-string "Unhandled Dylan condition: " stream)
             ;; As display prints it, through its class's print-object
             (dylan-display (unhandled-dylan-condition-object condition) stream))))

(defvar *reflected-error-tag* "Lisp condition: "
  "Used, by identity, to recognise a Dylan condition that merely reflects a
native Lisp one.")

;;; The compiler's own error procedure (dylan::error in the Scheme).

(defun dylan%error (string &rest args)
  (error 'dylan-condition :message string
                          :irritants args))

;;;; The implementation-specific interface used by runtime-exceptions

(defvar *dylan-handler-frames* '())

(defun implementation-specific/push-handler (type function test description thunk)
  (dylan%check-binding-stack)
  (let ((*dylan-handler-frames*
          (cons (list type function test description) *dylan-handler-frames*)))
    (funcall thunk)))

(defun implementation-specific/get-dylan-handler-frames ()
  *dylan-handler-frames*)

(defvar *batch* nil
  "True when the read-eval-print loop reads a file, not a person at a
terminal: bin/dylan < program.dyl.  No one is there to use the debugger,
which would take the program's next forms for its commands, so break
reports its message and carries on, and an unhandled error ends the run
(END-BATCH-RUN), as each does in a compiled program.")

(defun implementation-specific/enter-debugger (dylan-condition)
  (let ((message (with-output-to-string (s) (dylan-display dylan-condition s))))
    (if *batch*
        (progn
          (finish-output *standard-output*)
          (format *error-output* "~&Dylan break: ~a~%" message)
          (finish-output *error-output*))
        (break "Dylan breakpoint: ~a" message))))

(declaim (special <restart>))

(defun call-with-dylan-restarts (thunk &optional condition)
  "Call THUNK -- which enters the Lisp debugger -- with a Lisp restart for
each Dylan restart handler in effect that applies, and, when CONDITION's
recovery protocol allows it, one that returns.  Chapter 13: the debugger
ought to offer the user every restart for which a restart handler is
applicable, and to return if the condition's recovery protocol allows it.
A restart is made (with CONDITION as its condition:) to ask the handler's
test whether it applies; one whose class cannot be made so, as one with a
required init-keyword, is not offered.  Choosing one calls restart-query
on it, then signals it.  A description is a string or a function of a
stream."
  (labels ((safely (thunk)
             ;; THUNK's value, or NIL if it signals an error: the menu is
             ;; made in the debugger, where an error would open another
             (block safely
               (handler-case
                   (dylan%handler-bind
                    <error>
                    (make-dylan-callable
                     (lambda (c next-handler)
                       (declare (ignore c next-handler))
                       (return-from safely nil)))
                    dylan%false dylan%false
                    thunk)
                 (error () nil))))
           (made (type)
             ;; The restart, or NIL if it cannot be made
             (safely (lambda ()
                       (if condition
                           (dylan-call dylan/make type :condition condition)
                           (dylan-call dylan/make type)))))
           (describe-to (stream description default)
             (cond ((stringp description) (write-string description stream))
                   ((and description (not (false? description))
                         ;; Written whole, or not at all
                         (let ((text (safely
                                      (lambda ()
                                        (let ((s (%make-dylan-stream :string)))
                                          (dylan-call description s)
                                          (dylan-stream-result s))))))
                           (and text (plusp (length text))
                                (progn (write-string text stream) t)))))
                   (t (write-string default stream))))
           (bind (frames)
             (if (null frames)
                 (funcall thunk)
                 (destructuring-bind (type function test description)
                     (car frames)
                   (declare (ignore function))
                   (let ((restart (and (class? type) (subclass? type <restart>)
                                       (made type))))
                     (if (and restart
                              (or (null test) (false? test)
                                  (safely (lambda () (true? (dylan-call test restart))))))
                         (restart-bind
                             ((dylan-restart
                                (lambda ()
                                  (dylan-call dylan/restart-query restart)
                                  (dylan-call dylan/signal restart))
                                :report-function
                                (lambda (stream)
                                  (describe-to stream description
                                               (format nil "Signal a Dylan ~a"
                                                       (dylan-symbol->string
                                                        (class.debug-name type)))))))
                           (bind (cdr frames)))
                         (bind (cdr frames))))))))
    (cond
      ;; Read from a file, the program has no debugger to choose from a
      ;; menu: nothing is made for one (the restarts' initialize methods
      ;; are the program's)
      (*batch* (funcall thunk))
      ((and condition
            (safely (lambda () (true? (dylan-call dylan/return-allowed? condition)))))
       (block returned
         (restart-bind
             ((dylan-return
                (lambda ()
                  (return-from returned
                    (dylan-call dylan/return-query condition)))
                :report-function
                (lambda (stream)
                  (describe-to stream
                               (safely (lambda ()
                                         (dylan-call dylan/return-description condition)))
                               "Return from the signal"))))
           (bind (reverse *dylan-handler-frames*)))))
      (t (bind (reverse *dylan-handler-frames*))))))

;;; The control stack, which grows down (DYLAN%CHECK-STACK).

(declaim (inline implementation-specific/stack-pointer))
(defun implementation-specific/stack-pointer ()
  "The address the calling function's frame is at."
  (sb-sys:sap-int (sb-vm::current-sp)))

(defun implementation-specific/call-with-overflow-as-infinity (thunk)
  "Call THUNK with a float overflow giving an infinity, not an error."
  (sb-int:with-float-traps-masked (:overflow) (funcall thunk)))

(defun implementation-specific/stack-bounds ()
  "The lowest address of the calling thread's control stack, and its size."
  (let ((low (sb-sys:sap-int (sb-vm::current-thread-offset-sap
                              sb-vm::thread-control-stack-start-slot)))
        (high (sb-sys:sap-int (sb-vm::current-thread-offset-sap
                               sb-vm::thread-control-stack-end-slot))))
    (values low (- high low))))

;;; Heap exhaustion.  A copying collection needs room for what it copies,
;;; so with the heap half full SBCL may find none, and that is fatal: it
;;; reports "Heap exhausted" and, unless the lossage handler is off, waits
;;; in its low-level monitor for commands.  bin/dylan turns the handler off
;;; and keeps a soft limit: 2/5 of the heap's size, or a quarter of the
;;; memory its cgroup allows or the machine has (a collection's copying and
;;; the pages it keeps make the process's memory twice what is in use).  A
;;; collection that leaves more in use than that, and an eighth of it more
;;; than the last collection of everything left, starts a collection of
;;; everything, for what is in use after a collection of the young objects
;;; alone counts the older garbage; if that leaves more than the limit in
;;; use, the run reports "out of memory" and ends, as a compiled program
;;; whose heap fills does (runtime/c/gc-mps.c, ROOM_FOR).
;;; It is no error a handler could catch: the collection comes at any
;;; point, perhaps inside an update of the runtime's own tables, which an
;;; error there would leave half done.  A large request is checked against
;;; the limit at once (CHECK-ROOM), and is such an error, as in a compiled
;;; program.  Collections come often enough for the limit to be seen in
;;; time.

(defvar *heap-soft-limit* nil
  "Bytes of the heap in use past which a collection ends the run.")
(defvar *heap-limit-reached* nil
  "True while everything is collected to see whether the run must end, and
once it is being ended.")
(defvar *full-collection-left* 0
  "Bytes in use after the last collection of everything the limit started.")
(defvar *heap-limit-thread* nil "The thread that reports and ends the run.")

(defun read-first-line (file)
  (ignore-errors
    (with-open-file (in file) (read-line in nil))))

(defun cgroup-memory-limit ()
  "The least memory.max of this process's cgroup and those above it, in
bytes, or NIL if none is set."
  (let ((line (ignore-errors
               (with-open-file (in "/proc/self/cgroup")
                 (loop for line = (read-line in nil)
                       while line
                       when (and (> (length line) 3) (string= "0::" line :end2 3))
                         return (subseq line 3))))))
    (when line
      ;; LEAST stays NIL while no level has a number ("max" is no limit):
      ;; LOOP's MINIMIZE would leave it 0, a limit of nothing.
      (loop with path = (string-right-trim "/" line)
            with least = nil
            for value = (read-first-line (format nil "/sys/fs/cgroup~a/memory.max" path))
            when (and value (plusp (length value)) (every #'digit-char-p value))
              do (let ((bytes (parse-integer value)))
                   (setf least (if least (min least bytes) bytes)))
            while (plusp (length path))
            do (setf path (subseq path 0 (or (position #\/ path :from-end t) 0)))
            finally (return least)))))

(defun machine-memory ()
  "The machine's memory in bytes (MemTotal), or NIL."
  (ignore-errors
    (with-open-file (in "/proc/meminfo")
      (loop for line = (read-line in nil)
            while line
            when (and (> (length line) 9) (string= "MemTotal:" line :end2 9))
              return (* 1024 (parse-integer line :start 9 :junk-allowed t))))))

(defun end-out-of-memory ()
  "Report out of memory and end the run with status 1, as a compiled
program whose heap fills does: what was written to the standard output
first, the report after it."
  (ignore-errors (finish-output *standard-output*))
  (ignore-errors (finish-output sb-sys:*stdout*))
  (ignore-errors
    (format *error-output* "~&Dylan error: out of memory~%")
    (finish-output *error-output*))
  (sb-ext:exit :code 1 :abort t))

(defun collect-or-end ()
  "Collect everything; then, if more than the soft limit is still in use,
end the run, else go on."
  (sb-ext:gc :full t)
  (let ((in-use (sb-kernel:dynamic-usage)))
    (when (> in-use *heap-soft-limit*)
      (end-out-of-memory))
    (setf *full-collection-left* in-use
          *heap-limit-reached* nil)))

(defun check-heap-limit ()
  "After a collection (SB-EXT:*AFTER-GC-HOOKS*, run in SBCL's finalizer
thread): past the soft limit, and an eighth of it past what the last
collection of everything left, have the main thread collect everything
and, if that leaves too much, end the run, so that it writes nothing after
the report."
  (let ((limit *heap-soft-limit*))
    (when (and limit (not *heap-limit-reached*))
      (let ((in-use (sb-kernel:dynamic-usage)))
        (when (and (> in-use limit)
                   (> in-use (+ *full-collection-left* (floor limit 8))))
          (setf *heap-limit-reached* t)
          (let ((thread *heap-limit-thread*))
            (if (and thread (sb-thread:thread-alive-p thread))
                (sb-thread:interrupt-thread thread #'collect-or-end)
                (end-out-of-memory))))))))

(defun implementation-specific/limit-heap ()
  "Turn off SBCL's low-level monitor and set the soft limit, for the
current thread, the main one."
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "disable_lossage_handler" (function sb-alien:void)))
  (let ((limit (cl:reduce #'min (cons (floor (* 2 (sb-ext:dynamic-space-size)) 5)
                                      (mapcar (lambda (bytes) (floor bytes 4))
                                              (remove nil (list (cgroup-memory-limit)
                                                                (machine-memory))))))))
    (setf *heap-soft-limit* limit
          *heap-limit-reached* nil
          *full-collection-left* 0
          *heap-limit-thread* sb-thread:*current-thread*)
    ;; A collection at least every 1/8 of the limit, so that the limit is
    ;; seen in time: SBCL's interval grows with the heap's size.
    (setf (sb-ext:bytes-consed-between-gcs)
          (max (* 16 1024 1024) (min (sb-ext:bytes-consed-between-gcs) (floor limit 8)))))
  (pushnew 'check-heap-limit sb-ext:*after-gc-hooks*))

(defun implementation-specific/heap-room (collect)
  "How many bytes of the heap are free, up to the soft limit, if there is
one: after a full collection if COLLECT, else counting what is garbage as
used."
  (when collect
    (sb-ext:gc :full t))
  (- (or *heap-soft-limit* (sb-ext:dynamic-space-size)) (sb-kernel:dynamic-usage)))

(declaim (type fixnum *stack-guard* *stack-hard* *stack-floor*))
(defvar *stack-guard* 0
  "The soft limit of the stack (DYLAN%CHECK-STACK), or 0 if not found yet.")
(defvar *stack-hard* 0
  "The hard limit, below which an error from Lisp is reported, not
signalled (IMPLEMENTATION-SPECIFIC/CATCH-ALL-ERRORS).")
(defvar *stack-floor* 0
  "Half way through the hard reserve: the guard while the stack's
exhaustion is handled (DYLAN%STACK-EXHAUSTED).")

(defun find-stack ()
  "Set the limits from the calling thread's stack: two reserves at its
end, each an eighth of it, at most 1 MB and 4 MB (an interpreted frame is
larger than a compiled one), above the host's guard pages.  Under a soft
limit on the heap, the stack used is at most a quarter of that limit,
however small (Bugs10 L5): a deep recursion holds what each of its frames refers to,
and so exhausts the stack, an error a handler can catch, before it fills
the heap, which ends the run, as a compiled program's 8 MB stack is
exhausted first (Bugs09 L6)."
  (multiple-value-bind (low size) (implementation-specific/stack-bounds)
    (let ((usable (if *heap-soft-limit*
                      (min size (floor *heap-soft-limit* 4))
                      size)))
      (setf low (+ low (- size usable))
            size usable))
    (let* ((eighth (floor size 8))
           (hard (+ low (min eighth (* 1024 1024)))))
      (setf *stack-hard* hard
            *stack-floor* (+ low (floor (- hard low) 2))
            *stack-guard* (+ hard (min eighth (* 4 1024 1024)))))))

(defun implementation-specific/binding-stack-room ()
  "How many bytes are left of the calling thread's stack of dynamic
bindings, each handler's among them: SBCL's is 1 MB, of which the last
64 KB are guard pages."
  (- (* (- 1024 64) 1024) (sb-kernel::binding-stack-usage)))

(defun implementation-specific/induce-error (format-string format-args)
  (call-with-dylan-restarts
   (lambda ()
     (error 'dylan-condition
            :offered t
            :message format-string
            :irritants format-args))))

(defun implementation-specific/induce-type-error (value type)
  (call-with-dylan-restarts
   (lambda ()
     (error 'dylan-condition
            :offered t
            :message "~s is not an instance of ~s"
            :irritants (list value type)))))

(defun implementation-specific/return-from-error (dylan-condition)
  "Chapter 13: if a handler returns from ERROR, error bombs directly to the
debugger -- without signalling again, which would only find the same
handlers."
  (invoke-debugger
   (make-condition 'dylan-condition
                   :message "a handler returned from error: ~a"
                   :irritants (list dylan-condition))))

(defun implementation-specific/signal-unhandled-dylan-condition (dylan-condition)
  (call-with-dylan-restarts
   (lambda ()
     (error 'unhandled-dylan-condition :dylan-condition dylan-condition))
   dylan-condition))

(defun implementation-specific/warning (format-string format-args)
  "An unhandled warning's report, on the standard error, as a compiled
program prints it."
  (let ((message (dylan-format-message format-string format-args)))
    ;; What the program wrote before comes first, as in a compiled
    ;; program, whose standard output is flushed before it writes here.
    (finish-output *standard-output*)
    (format *error-output* "~&Dylan warning: ~a~%" message))
  (force-output *error-output*))

(defconstant +nested-traps-soft+ 6
  "With this many errors that SBCL raised from a trap -- a value of the
wrong type, a call with the wrong number of arguments -- each being
handled inside the last, the next is not reflected: \"the stack is
exhausted\" is signalled instead, as a compiled program signals it at its
stack's soft limit.")

(defconstant +nested-traps-hard+ 8
  "SBCL's runtime handles at most 8 such errors one inside another, and
dies on a ninth: at this many the next is declined, and reported as an
unhandled error, as a compiled program reports the runtime's errors
below its stack's hard limit.")

(defvar *nesting-exhausted* nil
  "True while the error that says the nesting is exhausted is handled.")
;;;; Errors from traps, out of the signal context
;;;;
;;;; SBCL runs the handlers of an error a trap raises -- a call with the
;;;; wrong number of arguments, a value of the wrong type, a floating-point
;;;; overflow -- inside the trap's signal context, and its runtime dies at
;;;; the ninth such context one inside another ("maximum interrupt nesting
;;;; depth").  A Dylan handler may make an error of that kind itself, its
;;;; handler another, and so on, as deep as the stack allows in a compiled
;;;; program.  So, where Dylan's handlers catch Lisp errors
;;;; (*ESCAPE-TRAPS*), the trap is made to return into a function that
;;;; signals its error again, out of the signal context: as if the trapped
;;;; code had called ERROR, in its dynamic environment.  This is done on
;;;; x86-64 Linux, where the trap's context is the kernel's signal frame;
;;;; elsewhere the nesting limits above end such errors.
;;;;
;;;; SBCL's own arrange_return_to_lisp_function writes 144 bytes below the
;;;; trapped stack pointer, past the 128-byte red zone, into the signal
;;;; frame -- harmless only on the alternate signal stack, where SBCL uses
;;;; it.  The function here never returns, so a return address, in the red
;;;; zone, is all the frame it needs.

(defvar *escape-traps* nil
  "True where Dylan's handlers catch Lisp errors (IMPLEMENTATION-SPECIFIC/
CATCH-ALL-ERRORS), and so an error from a trap is signalled out of it.")

(defun trap-escape-available-p ()
  #+(and x86-64 linux)
  (and (sb-sys:find-foreign-symbol-address "call_into_lisp")
       (sb-sys:find-foreign-symbol-address "os_context_pc_addr")
       t)
  #-(and x86-64 linux)
  nil)

#+(and x86-64 linux)
(defun escape-trap (context function)
  "Make the trap whose signal context is CONTEXT, a SAP, return into
FUNCTION, of no arguments, which must not return; then return from the
trap."
  (let* ((alien-context (sb-alien:sap-alien context (* sb-vm::os-context-t)))
         (sp (sb-vm:context-register alien-context sb-vm::rsp-offset))
         ;; A return address, 8 mod 16 as a call leaves the stack, within
         ;; the red zone: the trapped code, as if it had made the call.
         (new-sp (- (logandc2 (- sp 64) 15) 8)))
    (setf (sb-sys:sap-ref-64 (sb-sys:int-sap new-sp) 0)
          (sb-sys:sap-int (sb-vm:context-pc alien-context)))
    (sb-vm::%set-context-register alien-context sb-vm::rsp-offset new-sp)
    ;; call_into_lisp (FUNCTION, no argument vector, no arguments)
    (sb-vm::%set-context-register alien-context sb-vm::rdi-offset
                                  (sb-kernel:get-lisp-obj-address function))
    (sb-vm::%set-context-register alien-context sb-vm::rsi-offset 0)
    (sb-vm::%set-context-register alien-context sb-vm::rdx-offset 0)
    (setf (sb-sys:sap-ref-64
           (sb-alien:alien-funcall
            (sb-alien:extern-alien "os_context_pc_addr"
                                   (function sb-sys:system-area-pointer
                                             sb-sys:system-area-pointer))
            context)
           0)
          (sb-sys:find-foreign-symbol-address "call_into_lisp"))
    ;; The floating-point exceptions accrued, as SIGFPE-HANDLER clears them
    (sb-vm::context-set-floating-point-modes
     alien-context
     (dpb 0 sb-vm::float-sticky-bits
          (sb-vm::context-floating-point-modes alien-context)))
    (throw 'escape-trap nil)))

(defun call-escaping-trap (context thunk)
  "Call THUNK, which signals the error of the trap whose signal context is
CONTEXT, a SAP: out of the context, where that is done."
  (catch 'escape-trap
    (if (and *escape-traps* (trap-escape-available-p))
        (handler-bind ((error (lambda (condition)
                                #+(and x86-64 linux)
                                (escape-trap context (lambda () (error condition)))
                                #-(and x86-64 linux)
                                condition)))
          (funcall thunk))
        (funcall thunk))))

;;; SBCL calls INTERNAL-ERROR for each trap, and SIGFPE-HANDLER for each
;;; floating-point one, in the signal context.  A trap that execution may
;;; continue past is left alone.  The SIGFPE handler is installed again,
;;; to be the one encapsulated, as SBCL installs it when it starts.
(sb-ext:without-package-locks
  (unless (sb-int:encapsulated-p 'sb-kernel:internal-error 'dylan-escape-trap)
    (sb-int:encapsulate
     'sb-kernel:internal-error 'dylan-escape-trap
     (lambda (internal-error context continuable)
       (if continuable
           (funcall internal-error context continuable)
           (call-escaping-trap context
                               (lambda () (funcall internal-error context continuable)))))))
  #+(and x86-64 linux)
  (unless (sb-int:encapsulated-p 'sb-vm:sigfpe-handler 'dylan-escape-trap)
    (sb-int:encapsulate
     'sb-vm:sigfpe-handler 'dylan-escape-trap
     (lambda (sigfpe-handler signal info context)
       (call-escaping-trap context
                           (lambda () (funcall sigfpe-handler signal info context)))))
    (sb-sys:enable-interrupt sb-unix:sigfpe #'sb-vm:sigfpe-handler)))

(defun implementation-specific/end-if-output-failed (condition)
  "End the run, as a compiled program ends it, if CONDITION is a write to
the standard output that failed: no handler sees it, as its output may be
lost before any is told."
  (when (and (typep condition 'sb-int:simple-stream-error)
             (let ((stream (stream-error-stream condition)))
               (and (typep stream 'sb-sys:fd-stream)
                    (eql (sb-sys:fd-stream-fd stream) 1))))
    (let ((why (third (simple-condition-format-arguments condition))))
      (ignore-errors
       (format *error-output* "~&Dylan error: write: the standard output: ~a~%"
               (if (stringp why) why "the write failed"))
       (finish-output *error-output*))
      (sb-ext:exit :code 1 :abort t))))

(defun implementation-specific/catch-all-errors (handler thunk)
  ;; A handler that returns normally declines, and the condition goes on to
  ;; the next Lisp handler -- which is what
  ;; IMPLEMENTATION-SPECIFIC/LET-LISP-HANDLE-IT relies on.
  ;;
  ;; A Lisp error raised by a Dylan default handler has already been
  ;; offered to every Dylan handler, which all declined (chapter 13), so it
  ;; is not reflected back into Dylan a second time.
  ;;
  ;; Common Lisp turns a handler-bind's handlers off while one of them
  ;; runs, so HANDLER -- which runs the Dylan handlers -- runs inside a
  ;; handler-bind of its own: a Lisp error in a Dylan handler is reflected
  ;; too, as one the handler signals with error would be (there is no
  ;; condition wall, chapter 13).  A handler that fails on every condition
  ;; it is given would fail without end; +NESTED-TRAPS-SOFT+ and
  ;; +NESTED-TRAPS-HARD+ end it as a compiled program's stack limits do.
  (handler-bind ((error (lambda (condition)
                          (implementation-specific/end-if-output-failed condition)
                          (unless (and (typep condition
                                              '(or dylan-condition
                                                   unhandled-dylan-condition))
                                       (offered-to-dylan-p condition))
                            (let ((depth sb-kernel:*free-interrupt-context-index*))
                              (cond ((>= depth +nested-traps-hard+))
                                    ;; Below the hard limit the error is
                                    ;; reported, as a compiled program
                                    ;; reports its runtime's errors there
                                    ((dylan%below-hard-limit-p))
                                    ((and (>= depth +nested-traps-soft+)
                                          (not *nesting-exhausted*))
                                     (let ((*nesting-exhausted* t))
                                       (implementation-specific/catch-all-errors
                                        handler
                                        (lambda ()
                                          (dylan-call dylan/error "the stack is exhausted")))))
                                    (t
                                     (implementation-specific/catch-all-errors
                                      handler
                                      (lambda () (funcall handler condition))))))))))
    ;; Each error signalled out of a trap is signalled with ERROR, which
    ;; counts one inside another; the stack limits, not SBCL's ten, end
    ;; them, as in a compiled program.
    (let ((*escape-traps* t)
          (sb-kernel:*maximum-error-depth* most-positive-fixnum))
      (funcall thunk))))


(defun implementation-specific/reflect-condition (condition)
  "The format string and arguments of the Dylan <simple-error> that
reflects the Lisp CONDITION.  The errors the host signals for what Dylan
calls errors too -- a call with the wrong number of arguments, a value of
the wrong type, division by zero -- become Dylan's own, worded as the
compiler to C words them; any other Lisp condition is reflected as itself,
for the Lisp handlers to have back if no Dylan handler takes it."
  (typecase condition
    (dylan-condition
     (values (dylan-condition-message condition) (dylan-condition-irritants condition)))
    (program-error
     (let ((control (and (typep condition 'simple-condition)
                         (simple-condition-format-control condition))))
       ;; A Dylan function is a Lisp function of two hidden arguments --
       ;; the multiple-values vector and the next method -- and then the
       ;; Dylan ones, which are what the count is of.
       (if (and (stringp control) (search "invalid number of arguments" control))
           ;; The count is in the message, which has no arguments, as
           ;; in a compiled program.
           (values (format nil "wrong number of arguments (~a)"
                           (let ((n (car (simple-condition-format-arguments condition))))
                             (if (and (integerp n) (>= n 2)) (- n 2) n)))
                   '())
           (values *reflected-error-tag* (list condition)))))
    (division-by-zero (values "division by zero" '()))
    (arithmetic-error
     (values (format nil "arithmetic error: ~(~a~)" (type-of condition)) '()))
    (type-error
     ;; Worded as a compiled program's primitives word them, where they
     ;; have one.
     (let* ((expected (type-error-expected-type condition))
            (wording (cond ((eq expected 'list) "not a list")
                           ;; Storing into the car or cdr of what is
                           ;; not a pair
                           ((eq expected 'cons) "not a pair")
                           ((eq expected 'character) "not a character")
                           ((or (member expected '(integer fixnum))
                                (and (consp expected) (eq (car expected) 'integer)))
                            "not an integer")
                           ((eq expected 'number) "not a number")
                           ((eq expected 'real) "not a real number")
                           ((eq expected 'string) "not a string")
                           ((or (eq expected 'function)
                                (equal expected '(or function symbol)))
                            "not a function"))))
       (values (if wording
                   (concatenate 'string wording ": ~s")
                   (format nil "~~s is not of type ~(~a~)" expected))
               (list (type-error-datum condition)))))
    (simple-condition
     (let ((c (simple-condition-format-control condition)))
       (if (stringp c)
           (values c (simple-condition-format-arguments condition))
           (values *reflected-error-tag* (list condition)))))
    (t (values *reflected-error-tag* (list condition)))))

(defun implementation-specific/get-error-message (condition)
  (typecase condition
    (dylan-condition (dylan-condition-message condition))
    (simple-condition (let ((c (simple-condition-format-control condition)))
                        (if (stringp c) c *reflected-error-tag*)))
    (t *reflected-error-tag*)))

(defun implementation-specific/get-error-arguments (condition)
  (typecase condition
    (dylan-condition (dylan-condition-irritants condition))
    (simple-condition (if (stringp (simple-condition-format-control condition))
                          (simple-condition-format-arguments condition)
                          (list condition)))
    (t (list condition))))

(defun implementation-specific/is-reflected-error? (f-string f-args)
  (and (eq *reflected-error-tag* f-string)
       (consp f-args)
       (typep (car f-args) 'condition)
       (null (cdr f-args))))

(defun implementation-specific/let-lisp-handle-it (serious)
  (declare (ignore serious))
  ;; Returning declines the condition, so the remaining Lisp handlers run.
  nil)

;;;; Evaluation and file generation

(defun implementation-specific/eval (forms)
  "Evaluate the list of compiled top-level FORMS, returning the last value.
Compiled Dylan binds more variables than it always uses -- the two extra
arguments of the Dylan calling convention, for one -- so the style warnings
the host compiler would produce for it are muffled.  So is the host's
warning that a literal is changed: a Dylan program may change one, and
the warning is not the program's output.  A form of more functions than
the host can compile as one is interpreted by the host (Bugs08 L7)."
  (let ((result nil))
    (when (zerop *stack-hard*) (find-stack))
    (handler-bind ((style-warning #'muffle-warning)
                   #+sbcl (sb-int:constant-modified #'muffle-warning))
      (dolist (form forms result)
        (setf result
              (if (large-form-p form)
                  (let ((split (split-deep-calls form)))
                    (if (too-many-functions-p split)
                        (let (#+sbcl (sb-ext:*evaluator-mode* :interpret))
                          (eval form))
                        (eval `(locally (declare (optimize (compilation-speed 3) (speed 0)
                                                           (debug 0) (space 1)
                                                           #+sbcl (sb-c::store-xref-data 0)
                                                           #+sbcl (sb-c:store-source-form 0)))
                                 ,split))))
                  (eval form)))))))

(defparameter +most-functions+ 2000
  "The most functions a compiled top-level form may make, LAMBDA, FLET and
LABELS functions all counted, to be compiled by the host.  SBCL compiles a
form's functions as one code object, of at most 2047 functions (its count
is an (UNSIGNED-BYTE 11)), and so cannot compile a Dylan form of methods,
unwind-protects or handler-cases nested a few hundred or thousand deep;
SBCL's interpreter runs it.")

(defun too-many-functions-p (form)
  "Does FORM make more than +MOST-FUNCTIONS+ functions?  L's translation
makes its functions itself, not by the macros it uses, so FORM unexpanded
shows them."
  (let ((count 0))
    (labels ((walk (x)
               (when (consp x)
                 (let ((head (car x)))
                   (cond ((eq head 'quote) (return-from walk))
                         ((member head '(lambda #+sbcl sb-int:named-lambda))
                          (incf count))
                         ((and (member head '(flet labels)) (consp (cdr x))
                               (listp (cadr x)))
                          (incf count (length (cadr x))))))
                 (when (> count +most-functions+)
                   (return-from too-many-functions-p t))
                 (loop for tail = x then (cdr tail)
                       while (consp tail)
                       do (walk (car tail))))))
      (walk form)
      nil)))

(defparameter +large-form+ 2000
  "A compiled top-level form of more conses than this is compiled by the
host for its compilation's speed, which grows faster than the form.")

(defparameter +split-depth+ 50
  "In a large form, each call this many calls deep in the arguments of
others is compiled by the host as a function of its own.")

(declaim (notinline compiled-apart))
(defun compiled-apart (function)
  "FUNCTION, which the host compiler cannot see is called only here, and so
compiles as a function of its own."
  function)

(defun split-deep-calls (form)
  "FORM, with each argument of a call nested +SPLIT-DEPTH+ calls deep
made a function of its own, called at once.  The host compiler's time and
memory grow with the square of the number of values held while an
argument is evaluated -- the function and the arguments before it, of
every call around it -- and those of the calls outside a function are not
held within it."
  (labels ((walk (x depth)
             (cond ((atom x) x)
                   ((eq (car x) 'quote) x)
                   ((eq (car x) 'dylan%call)
                    (list* (first x) (second x)
                           (mapcar (lambda (operand)
                                     (let ((new (walk operand (1+ depth))))
                                       (if (and (consp new)
                                                (zerop (mod (1+ depth) +split-depth+)))
                                           `(funcall (the function
                                                          (compiled-apart (lambda () ,new))))
                                           new)))
                                   (cddr x))))
                   (t (walk-list x depth))))
           (walk-list (x depth)
             (let* ((head (list nil))
                    (tail head))
               (loop while (consp x)
                     do (setf tail (setf (cdr tail) (list (walk (car x) depth))))
                        (setf x (cdr x)))
               (setf (cdr tail) x)
               (cdr head))))
    (walk form 0)))

(defun large-form-p (form)
  "Has FORM more than +LARGE-FORM+ conses?"
  (let ((count 0))
    (labels ((walk (x)
               (loop while (consp x)
                     do (when (> (incf count) +large-form+)
                          (return-from large-form-p t))
                        (walk (car x))
                        (setf x (cdr x)))))
      (walk form)
      nil)))

(defun lisp-pp (object &optional (stream *standard-output*))
  "Pretty print OBJECT as Common Lisp, for the compiler's file output.
Unlike PP this uses the standard dispatch table, so that what is written
can be read back."
  (let ((*print-case* :downcase)
        (*print-right-margin* 79)
        (*print-readably* nil)
        (*print-pretty* t)
        (*package* (find-package '#:dylan))
        (*print-false-for-lisp* t))
    (pprint object stream))
  object)

(defun implementation-specific/generate-file (in-exprs out-forms stream)
  (format stream "~&;;;; Input expressions:~%")
  (dolist (expr in-exprs)
    (let ((text (with-output-to-string (s) (pp expr s))))
      (with-input-from-string (s text)
        (loop for line = (read-line s nil) while line
              do (format stream "~:[~;; ~]~a~%" (plusp (length line)) line)))))
  (format stream "~&~%;;;; Compiled output:~%~%")
  (format stream "(in-package #:dylan)~%")
  (dolist (form out-forms)
    (lisp-pp form stream)
    (terpri stream)))


;;;; Language extensions
;;;
;;; The MIT kit added three Dylan-visible procedures of its own (pp,
;;; scheme-variable and scheme-procedure); the Common Lisp equivalents are
;;; defined in runtime-extensions.lisp.  Only the names are needed here,
;;; because compiler.lisp splices this table into
;;; DYLAN%LISP-NAMES-OF-PREDEFINED-NAMES at load time, before the runtime
;;; has been built.

(declaim (special dylan/pp dylan/lisp-variable dylan/lisp-procedure))

(defparameter implementation-specific/additional-dylan-bindings
  '((pp dylan/pp)
    (lisp-variable dylan/lisp-variable)
    (lisp-procedure dylan/lisp-procedure)
    ;; The compiler to C's threads, which do not exist here
    ;; (runtime-extensions.lisp), so that both dylan modules export them
    (<thread> <thread>)
    (<lock> <lock>)
    (<recursive-lock> <recursive-lock>)
    (<condition-variable> <condition-variable>)
    (<atomic-integer> <atomic-integer>)
    (<thread-error> <thread-error>)
    (make-thread dylan/make-thread)
    (join-thread dylan/join-thread)
    (current-thread dylan/current-thread)
    (thread-yield dylan/thread-yield)
    (thread-error-thread dylan/thread-error-thread)
    (thread-error-condition dylan/thread-error-condition)
    (acquire-lock dylan/acquire-lock)
    (release-lock dylan/release-lock)
    (wait-condition-variable dylan/wait-condition-variable)
    (notify-condition-variable dylan/notify-condition-variable)
    (notify-all-condition-variable dylan/notify-all-condition-variable)
    (atomic-value dylan/atomic-value)
    (atomic-add! dylan/atomic-add!)
    (atomic-compare-and-swap! dylan/atomic-compare-and-swap!)))
