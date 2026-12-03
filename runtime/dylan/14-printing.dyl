module: dylan

;;; Copyright 2026 Blake McBride.  See ../../LICENSE.
;;;
;;; Streams and printing.
;;;
;;; The manual uses streams -- print takes stream:, a handler's description
;;; is a function of a stream, and chapter 13's examples call format -- but
;;; defines none.  These are an extension (CompilerPlan.md, Phase 8):
;;;
;;;   <stream>, *standard-output*, *standard-error*
;;;   (make <string-stream>) and (stream-contents s), its characters so far
;;;   (format stream control argument ...): ~a, ~s and ~d write an argument
;;;     as display, write and display do; ~% and ~& a newline; ~~ a tilde.
;;;     A STREAM of #t means *standard-output*; of #f, answer a string.
;;;
;;; The Common Lisp implementation prints the same way (src/compat.lisp,
;;; src/runtime-printing.lisp):
;;;
;;;   (print object #key stream verbose)  as write does, then a newline
;;;   (write object #key stream)          strings in quotes, characters #\c
;;;   (display object #key stream)        strings and characters as they are
;;;   (newline #key stream)  (write-line object #key stream)
;;;   (pp object #key stream)             as print, laid out over lines
;;;
;;; How an object prints is the generic function print-object (object
;;; stream escape?), to which programs add methods.

;;; Streams

(define-class <stream> (<object>))
(define-method make ((class (singleton <stream>)) #rest arguments #key) (%abstract class))

(define-class <%fd-stream> (<stream>)
  (%fd init-keyword: fd:))

(define-class <string-stream> (<stream>)
  ;; Its characters so far: the first %fill of %buffer, a string of the
  ;; library's own, which no program's method reads or makes (Bugs02
  ;; B10).  A <byte-string> until a wide character is put, then a
  ;; <unicode-string>: a byte a character, not a word (Bugs08 C13).
  (%buffer init-function: (method () (%make-byte-string 32 #\space)))
  (%fill init-value: 0)
  ;; The condition whose message print writes to it (%condition-text)
  (%message-of init-value: #f))

;;; A stream is not copied: a copy would share its buffer, or its file,
;;; with the original, as the interactive implementation's streams cannot
;;; be copied at all.
(define-method shallow-copy ((s <%fd-stream>))
  (error "shallow-copy: cannot copy: ~s" s))
(define-method shallow-copy ((s <string-stream>))
  (error "shallow-copy: cannot copy: ~s" s))

;;; A string stream for the library's own use is made as L makes one:
;;; not by make, nor initialized by initialize, whose methods a program
;;; may add, but copied from one made before any program's method is.
(define %blank-string-stream (make <string-stream>))
(define %new-string-stream
  (method ()
    (bind ((s (%shallow-copy %blank-string-stream)))
      (set! (%buffer s) (%make-byte-string 32 #\space))
      s)))

;;; Room in S's buffer for N more characters, wide ones if WIDE?
(define %stream-room
  (method (s n wide?)
    (bind ((buffer (%buffer s))
           (fill (%fill s))
           (size (%vector-size buffer))
           (widen? (and wide? (id? (%object-class buffer) <byte-string>))))
      (when (or widen? (binary< size (binary+ fill n)))
        (bind ((new-size (if (binary< size (binary+ fill n))
                             (%max (binary+ fill n) (binary* 2 size))
                             size))
               (new (if (id? (%object-class buffer) <byte-string>)
                        (if widen?
                            (%make-unicode-string new-size #\space)
                            (%make-byte-string new-size #\space))
                        (%make-unicode-string new-size #\space))))
          (%replace-vector! new 0 buffer 0 fill)
          (set! (%buffer s) new))))))

;;; Whether the library's string X has a character beyond a byte
(define %wide-string?
  (method (x)
    (and (id? (%object-class x) <unicode-string>)
         (bind-methods ((scan (i)
                          (and (binary< i (%vector-size x))
                               (or (%wide-character? (%vector-element x i))
                                   (scan (binary+ i 1))))))
           (scan 0)))))

(define *standard-output* (make <%fd-stream> fd: 1))
(define *standard-error* (make <%fd-stream> fd: 2))

;;; Write a string or a character
(define-generic-function %put (stream x))
;;; The characters of a program's string S, each given to PUT, by its
;;; iteration protocol
(define %program-string-characters
  (method (s put)
    (for-each ((c s)) ()
      (unless (%instance? c <character>)
        (error "a string holds only characters: ~s" c))
      (put c))))

;;; A program's string is written a character at a time, as on a string
;;; stream (Bugs10 B5).
(define-method %put ((s <%fd-stream>) x)
  (if (and (%instance? x <string>) (not (%library-string? x)))
      (%program-string-characters x (method (c) (%write-fd (%fd s) c)))
      (%write-fd (%fd s) x)))
;;; print-object given what is no stream (the library writes only
;;; characters and strings)
(define-method %put ((s <object>) x) (error "not a stream: ~s" s))
(define-method %put ((s <string-stream>) (c <character>))
  (%stream-room s 1 (%wide-character? c))
  (%vector-element-setter (%buffer s) (%fill s) c)
  (set! (%fill s) (binary+ (%fill s) 1)))
;;; The library's strings are read as the library reads them, not by the
;;; generic functions; a program's string, by them.
(define-method %put ((s <string-stream>) (x <string>))
  (if (%library-string? x)
      (bind ((n (%vector-size x)))
        (%stream-room s n (%wide-string? x))
        (%replace-vector! (%buffer s) (%fill s) x 0 n)
        (set! (%fill s) (binary+ (%fill s) n)))
      (%program-string-characters x (method (c) (%put s c)))))

(define stream-contents
  (method (s)
    (unless (id? (%object-class s) <string-stream>)
      (error "stream-contents: not a string stream: ~s" s))
    ;; Its characters, copied straight into a string of the buffer's
    ;; class, which is a <unicode-string> only once a wide character was
    ;; put (Bugs08 C13)
    (bind ((chars (%buffer s))
           (count (%fill s)))
      (%replace-vector! (if (id? (%object-class chars) <byte-string>)
                            (%make-byte-string count #\space)
                            (%make-unicode-string count #\space))
                        0 chars 0 count))))

(define %stream
  (method (stream)
    (cond ((or (not stream) (id? stream #t)) *standard-output*)
          ;; Only the library's streams: a program's subclass of
          ;; <stream> has no way to take characters.
          ((or (id? (%object-class stream) <%fd-stream>)
               (id? (%object-class stream) <string-stream>))
           stream)
          (else: (error "not a stream: ~s" stream)))))

;;; print-object.  The library's methods answer the object, as the Common
;;; Lisp implementation's do.

(define-generic-function print-object (object stream escape?))

;;; The elements of a deque, vector, string or stretchy vector of the
;;; library's own class as the library reads them (Bugs08 B5, as C14 for
;;; simple object vectors); those of any other sequence by the iteration
;;; protocol.
(define %print-elements
  (method (s stream escape?)
    (if (or (%library-vector? s) (id? (%object-class s) <deque>))
        (dotimes (i (%library-size s))
          (unless (id? i 0) (%put stream #\space))
          (print-object (%library-element s i %no-default) stream escape?))
        (for ((state (%initial-state s) (%next-state s state))
              (first? #t #f))
             ((not state))
          (unless first? (%put stream #\space))
          (print-object (%current-element s state) stream escape?)))))

;;; The name of a class or function, a symbol of the library's own class,
;;; as the library writes it, not by print-object, whose methods a
;;; program may add (Bugs02 B10)
(define %put-name
  (method (name stream)
    (if (id? (%object-class name) <symbol>)
        (%put stream (%symbol-name name))
        (print-object name stream #f))))

(define-method print-object ((x <object>) stream escape?)
  (%put stream "{instance of ")
  (%put-name (%class-name (%object-class x)) stream)
  (%put stream #\})
  x)

;;; An instance of a program's subclass of one of the classes whose
;;; instances the runtime makes itself -- <number>, <symbol>, <keyword>,
;;; <character>, <class>, <generic-function>, <method>, <singleton> and
;;; <slot-descriptor> -- has none of their contents: it prints as any
;;; other instance does, unless its class has a method of its own.
(define-method print-object ((x <number>) stream escape?)
  (if (%number? x)
      (%put stream (%number->string x))
      (next-method))
  x)
(define-method print-object ((x <symbol>) stream escape?)
  (if (id? (%object-class x) <symbol>)
      (%put stream (%symbol-name x))
      (next-method))
  x)
(define-method print-object ((x <keyword>) stream escape?)
  (if (id? (%object-class x) <keyword>)
      (begin
        (%put stream (%symbol-name x))
        (%put stream #\:))
      (next-method))
  x)
(define-method print-object ((x <boolean>) stream escape?)
  (%put stream (if x "#t" "#f"))
  x)
(define-method print-object ((x <empty-list>) stream escape?)
  (%put stream "()")
  x)

(define %character-names
  (list (cons #\space "space") (cons #\newline "newline") (cons (as <character> 9) "tab")
        (cons (as <character> 13) "return") (cons (as <character> 12) "page")
        (cons (as <character> 0) "null") (cons (as <character> 127) "rubout")
        (cons (as <character> 8) "backspace") (cons (as <character> 27) "escape")))

(define-method print-object ((x <character>) stream escape?)
  (cond ((not (id? (%object-class x) <character>)) (next-method))
        (escape?
         (%put stream "#\\")
         (bind ((name (%list-find-pair x %character-names)))
           (%put stream (if name (cdr name) x))))
        (else: (%put stream x)))
  x)

;;; A string of the library's own is read as the library reads it, not
;;; by the generic functions (Bugs08 C14); a program's, by them.
(define-method print-object ((x <string>) stream escape?)
  (if escape?
      (bind-methods ((put (c)
                       (when (or (id? c #\") (id? c #\\)) (%put stream #\\))
                       (%put stream c)))
        (%put stream #\")
        (if (%library-string? x)
            (dotimes (i (%vector-size x)) (put (%vector-element x i)))
            (%program-string-characters x put))
        (%put stream #\"))
      (%put stream x))
  x)

;;; A list prints in full: ''+ is (quote +) (chapter 8).
(define-method print-object ((x <pair>) stream escape?)
  (%put stream #\()
  (bind-methods ((loop (l first?)
                   (cond ((%pair? l)
                          (unless first? (%put stream #\space))
                          (print-object (car l) stream escape?)
                          (loop (cdr l) #f))
                         ((id? l '()) #f)
                         (else: (%put stream " . ") (print-object l stream escape?)))))
    (loop x #t))
  (%put stream #\))
  x)

(define-method print-object ((x <simple-object-vector>) stream escape?)
  (%put stream "#(")
  ;; Its elements as the library reads them (Bugs08 C14)
  (dotimes (i (%vector-size x))
    (unless (id? i 0) (%put stream #\space))
    (print-object (%vector-element x i) stream escape?))
  (%put stream #\))
  x)

;;; Whether the sequence S has an element: one %print-elements reads
;;; directly as the library reads it, not by a program's initial-state
;;; (Bugs09 C1), any other by the iteration protocol
(define %some-element?
  (method (s)
    (if (or (%library-vector? s) (id? (%object-class s) <deque>))
        (binary< 0 (%library-size s))
        (%initial-state s))))

;;; Other sequences: their class and their elements
(define-method print-object ((x <sequence>) stream escape?)
  (%put stream #\{)
  (%put-name (%class-name (%object-class x)) stream)
  (when (%some-element? x)
    (%put stream #\space)
    (if (%library-size x)
        (%print-elements x stream escape?)
        (%put stream "...")))
  (%put stream #\})
  x)

;;; An array: <array> and its elements, in row-major order, as the
;;; library reads them (Bugs08 B5)
(define-method print-object ((x <%general-array>) stream escape?)
  (%put stream "{<array>")
  (when (if (id? (%object-class x) <%general-array>)
            (binary< 0 (%vector-size (%data x)))
            (%initial-state x))
    (%put stream #\space)
    (if (id? (%object-class x) <%general-array>)
        (bind ((data (%data x)))
          (dotimes (i (%vector-size data))
            (unless (id? i 0) (%put stream #\space))
            (print-object (%vector-element data i) stream escape?)))
        (%print-elements x stream escape?)))
  (%put stream #\})
  x)

(define-method print-object ((x <range>) stream escape?)
  (%put stream "{range ")
  (print-object (%from x) stream escape?)
  (%put stream " by ")
  (print-object (%by x) stream escape?)
  (when (%size x)
    (%put stream " size ")
    (print-object (%size x) stream escape?))
  (%put stream #\})
  x)

;;; A table: its keys and elements, of one of the library's own class as
;;; the library reads them (Bugs08 B5)
(define-method print-object ((x <table>) stream escape?)
  (%put stream "{table")
  (if (id? (%object-class x) <table>)
      (for ((state (%table-from x 0) (%table-next x state)))
           ((not state))
        (%put stream #\space)
        (print-object (car (car (cdr state))) stream escape?)
        (%put stream " => ")
        (print-object (cdr (car (cdr state))) stream escape?))
      (for ((state (%initial-state x) (%next-state x state)))
           ((not state))
        (%put stream #\space)
        (print-object (%current-key x state) stream escape?)
        (%put stream " => ")
        (print-object (%current-element x state) stream escape?)))
  (%put stream #\})
  x)

(define-method print-object ((x <class>) stream escape?)
  (if (id? (%object-class x) <class>)
      (begin
        (%put stream "{the class ")
        (%put-name (%class-name x) stream)
        (%put stream #\}))
      (next-method))
  x)

;;; Generic functions and methods print as the manual's examples show them
;;; (chapters 3, 8, 10 and 11).
(define-method print-object ((x <generic-function>) stream escape?)
  (if (id? (%object-class x) <generic-function>)
      (bind ((name (%generic-name x)))
        (if name
            (begin
              (%put stream "{the generic function ")
              (%put-name name stream)
              (%put stream #\}))
            (%put stream "{an anonymous generic function}")))
      (next-method))
  x)

(define-method print-object ((x <method>) stream escape?)
  (if (id? (%object-class x) <method>)
      (bind ((owner (%method-owner x))
             (name (%method-name x)))
        (cond (owner
               (%put stream "{a method on ")
               (bind ((g (%generic-name owner)))
                 (if g
                     (%put-name g stream)
                     (%put stream "an anonymous generic function")))
               (%put stream #\}))
              (name
               (%put stream "{method ")
               (%put-name name stream)
               (%put stream #\}))
              (else: (%put stream "{an anonymous method}"))))
      (next-method))
  x)

(define-method print-object ((x <singleton>) stream escape?)
  (if (id? (%object-class x) <singleton>)
      (begin
        (%put stream "{singleton ")
        (print-object (%singleton-object x) stream #t)
        (%put stream #\}))
      (next-method))
  x)

(define-method print-object ((x <thread>) stream escape?)
  (%put stream "{thread}")
  x)

(define-method print-object ((x <slot-descriptor>) stream escape?)
  (if (id? (%object-class x) <slot-descriptor>)
      (begin
        (%put stream "{slot ")
        (%put-name (%generic-name (%slot-raw-getter x)) stream)
        (%put stream #\}))
      (next-method))
  x)

(define-method print-object ((x <stream>) stream escape?)
  (%put stream "{stream}")
  x)

;;; A condition prints as its message (chapter 13).  Chapter 13: print of
;;; a condition, when not verbose, prints its message, and a program may
;;; define a method for print on its own condition class.  So the text is
;;; what print writes, given verbose: #f, to a string stream that records
;;; the condition; print's method for any object writes the message there,
;;; as does this when it is printing on that stream.
(define %message-stream?
  (method (stream c)
    (and (%instance? stream <string-stream>) (id? (%message-of stream) c))))

(define-method print-object ((c <condition>) stream escape?)
  (if (%message-stream? stream c)
      (%put stream (%condition-message c))
      (bind ((s (%new-string-stream)))
        (set! (%message-of s) c)
        (print c stream: s verbose: #f)
        (%put stream (stream-contents s))))
  c)

;;; A condition as display prints it, through any print-object method of
;;; its class: what the debugger of last resort reports.
(define %condition-text
  (method (c)
    (bind ((s (%new-string-stream)))
      (print-object c s #f)
      (stream-contents s))))

;;; Whether the condition E is the error that the stack is exhausted
(define %stack-exhausted?
  (method (e)
    (and (id? (%object-class e) <simple-error>)
         (bind ((text (condition-format-string e))
                (want "the stack is exhausted"))
           (and (%library-string? text)
                (binary= (%vector-size text) (%vector-size want))
                (for ((i 0 (binary+ i 1)))
                     ((or (binary= i (%vector-size want))
                          (not (id? (%vector-element text i) (%vector-element want i))))
                      (binary= i (%vector-size want)))))))))

;;; The text an unhandled condition is reported with: %condition-text; or,
;;; if printing it exhausts the stack -- an object it names nested too
;;; deep -- the condition's own message, written straight to a stream as
;;; far as the stack allows, and " ...", so that the report still names
;;; the error (Bugs09 C3).  A condition with no message of its own is
;;; reported as the stack exhausted, as before.
(define %report-text
  (method (c)
    (handler-case (%condition-text c)
      ((<simple-error> condition: e test: %stack-exhausted?)
       (bind ((s (%new-string-stream))
              (parts (%message-parts c)))
         (if (not parts)
             (%condition-text e)
             (handler-case (begin (%write-message s (car parts) (cdr parts))
                                  (stream-contents s))
               ((<simple-error> test: %stack-exhausted?)
                (%put s " ...")
                (stream-contents s)))))))))

;;; The control string and arguments of the message of the library's own
;;; condition C (01-conditions.dyl, 20-threads.dyl), as a pair, or #f
(define %message-parts
  (method (c)
    (cond ((or (%instance? c <simple-error>) (%instance? c <simple-warning>))
           (cons (condition-format-string c) (condition-format-arguments c)))
          ((%instance? c <type-error>)
           (cons "~s is not an instance of ~s"
                 (list (type-error-value c) (type-error-expected-type c))))
          ((%instance? c <thread-error>)
           (cons "a thread ended with an unhandled condition: ~a"
                 (list (thread-error-condition c))))
          (else: #f))))

;;; A condition's message (chapter 13): CONTROL with ~a and ~d writing an
;;; argument as display does, ~s as write does, ~% and ~& a newline and ~~
;;; a tilde, and any other directive as it is written; the ARGUMENTS no
;;; directive uses follow, each after a space, as display writes them.  A
;;; CONTROL that is not a string is displayed.
(define %message-text
  (method (control arguments)
    (bind ((s (%new-string-stream)))
      (%write-message s control arguments)
      (stream-contents s))))

;;; %message-text, written to the string stream S
(define %write-message
  (method (s control arguments)
    (bind-methods ((put (escape?)
                     (unless (id? arguments '())
                       (print-object (car arguments) s escape?)
                       (set! arguments (cdr arguments))))
                   (scan (i n)
                     (when (binary< i n)
                       (bind ((c (%library-element control i %no-default)))
                         (if (and (id? c #\~) (binary< (binary+ i 1) n))
                             (bind ((d (%char-downcase (%library-element control (binary+ i 1) %no-default))))
                               (cond ((or (id? d #\a) (id? d #\d)) (put #f))
                                     ((id? d #\s) (put #t))
                                     ((or (id? d #\%) (id? d #\&)) (%put s #\newline))
                                     ((id? d #\~) (%put s #\~))
                                     (else: (%put s c) (%put s (%library-element control (binary+ i 1) %no-default))))
                               (scan (binary+ i 2) n))
                             (begin (%put s c) (scan (binary+ i 1) n)))))))
      (if (%instance? control <string>)
          (scan 0 (%library-size control))
          (print-object control s #f))
      ;; The rest of the arguments' list by its pairs, as the interactive
      ;; implementation writes them, and any other collection by its
      ;; iteration (Bugs09 B1)
      (for ((l (if (%instance? arguments <list>) arguments (%iterated-elements arguments))
               (cdr l)))
           ((not (%pair? l)))
        (%put s #\space)
        (print-object (car l) s #f)))))

;;; The functions

(define write
  (method (object #key stream)
    (print-object object (%stream stream) #t)
    object))

(define display
  (method (object #key stream)
    (print-object object (%stream stream) #f)
    object))

(define newline
  (method (#key stream)
    (%put (%stream stream) #\newline)
    #f))

(define-generic-function print (object #key stream verbose))
(define-method print (object #key stream verbose)
  (bind ((s (%stream stream)))
    (if (and (not verbose) (%instance? object <condition>) (%message-stream? s object))
        ;; A condition's message (print-object on <condition>)
        (print-object object s #f)
        (begin
          (print-object object s #t)
          (%put s #\newline)))
    object))

(define write-line
  (method (object #key stream)
    (bind ((s (%stream stream)))
      (print-object object s #t)
      (%put s #\newline)
      object)))

;;; pp lays an object out as src/runtime-printing.lisp's PRETTY-PRINT
;;; does: an object whose printed form fits on what is left of a line of
;;; 79 columns is printed as print prints it; otherwise a proper list
;;; headed by a symbol has after its head as many of its elements as fit
;;; on the line (the first, laid out, if none does), and then each further
;;; element on a line of its own, indented two columns past the
;;; parenthesis; any other proper list has each element on a line of its
;;; own, one column past the parenthesis; a vector has them two columns
;;; past the #; and anything else is printed as print prints it.

(define %printed-form
  (method (object)
    (bind ((s (%new-string-stream)))
      (print-object object s #t)
      (stream-contents s))))

(define %proper-list?
  (method (x)
    (bind-methods ((loop (l) (if (%pair? l) (loop (cdr l)) (id? l '()))))
      (and (%pair? x) (loop x)))))

(define %fits?
  (method (column text) (not (binary< 79 (binary+ column (%library-size text))))))

(define %pretty-print
  (method (object s column)
    (bind ((flat (%printed-form object)))
      (bind-methods ((lines (elements indent)
                       ;; Each of ELEMENTS on a new line at INDENT
                       ;; (by its pairs: a proper list's tail, Bugs09 B1)
                       (for ((l elements (cdr l))) ((id? l '()))
                         (%put s #\newline)
                         (for ((i 0 (binary+ i 1))) ((not (binary< i indent)))
                           (%put s #\space))
                         (%pretty-print (car l) s indent))))
        (cond ((%fits? column flat) (%put s flat))
              ((%proper-list? object)
               (bind ((head (car object)))
                 (%put s #\()
                 (if (%instance? head <symbol>)
                     (bind ((name (%printed-form head))
                            (at (binary+ (binary+ column 1) (%library-size name)))
                            (rest (cdr object)))
                       (%put s name)
                       ;; The elements that fit on the head's line
                       (bind-methods ((fill ()
                                        (unless (id? rest '())
                                          (bind ((next (%printed-form (car rest))))
                                            (when (%fits? (binary+ at 1) next)
                                              (%put s #\space)
                                              (%put s next)
                                              (set! at (binary+ at (binary+ 1 (%library-size next))))
                                              (set! rest (cdr rest))
                                              (fill))))))
                         (fill))
                       (when (and (not (id? rest '())) (id? rest (cdr object)))
                         (%put s #\space)
                         (%pretty-print (car rest) s (binary+ at 1))
                         (set! rest (cdr rest)))
                       (lines rest (binary+ column 2)))
                     (begin
                       (%pretty-print head s (binary+ column 1))
                       (lines (cdr object) (binary+ column 1))))
                 (%put s #\))))
              ((and (%instance? object <simple-object-vector>) (binary< 0 (%vector-size object)))
               (%put s "#(")
               (%pretty-print (%library-element object 0 %no-default) s (binary+ column 2))
               (lines (cdr (%list-of object)) (binary+ column 2))
               (%put s #\)))
              (else: (%put s flat)))))))

(define pp
  (method (object #key stream)
    (bind ((s (%stream stream)))
      (%pretty-print object s 0)
      (%put s #\newline)
      object)))

;;; format

(define format
  (method (stream control #rest arguments)
    (unless (%instance? control <string>)
      (error "format: not a string: ~s" control))
    (bind ((s (if (not stream) (%new-string-stream) (%stream stream)))
           (n (%library-size control)))
      (bind-methods ((next-argument ()
                       (if (id? arguments '())
                           (error "format: too few arguments for ~s" control)
                           (bind ((a (car arguments)))
                             (set! arguments (cdr arguments))
                             a)))
                     (scan (i)
                       (when (binary< i n)
                         (bind ((c (%library-element control i %no-default)))
                           (if (and (id? c #\~) (binary< (binary+ i 1) n))
                               (begin
                                 (bind ((d (%char-downcase (%library-element control (binary+ i 1) %no-default))))
                                   (cond ((or (id? d #\a) (id? d #\d))
                                          (print-object (next-argument) s #f))
                                         ((id? d #\s) (print-object (next-argument) s #t))
                                         ((or (id? d #\%) (id? d #\&)) (%put s #\newline))
                                         ((id? d #\~) (%put s #\~))
                                         ;; Any other: as it is written
                                         (else: (%put s c)
                                                (%put s (%library-element control (binary+ i 1) %no-default)))))
                                 (scan (binary+ i 2)))
                               (begin (%put s c) (scan (binary+ i 1))))))))
        (scan 0))
      (if stream #f (stream-contents s)))))
