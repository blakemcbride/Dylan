;;;; Copyright 2026 Blake McBride.  See ../LICENSE.
;;;;
;;;; The command line of the Dylan-to-C compiler (CompilerPlan.md, Phase
;;;; 10), run by bin/dylanc:
;;;;
;;;;     dylanc [options] file.dyl ...
;;;;
;;;; compiles the files, in order, with the library into one program: C,
;;;; then an executable, by the C compiler and the runtime library.  The
;;;; exit status is 0 on success, 1 if the program or the C compiler had
;;;; errors, and 2 for a bad command line.

(in-package #:cl-user)

(let ((*standard-output* (make-broadcast-stream)))
  (load (merge-pathnames "load.lisp" (or *load-truename* *default-pathname-defaults*))))

(require :sb-posix)

(in-package #:dylan-compiler)

(defparameter *usage* "Usage: dylanc [options] file.dyl ...

Compile the Dylan files, in order, into one executable.

Options:
  -o FILE          the executable (default: the first file's name, less .dyl)
  -O0 -O1 -O2 -O3  how much the C compiler optimizes (default -O2)
  -Os              a small executable: optimized for size, unused code dropped
                   (the library compiled with the program, as --whole)
  --whole          compile the library with the program, not apart (the
                   library's C, compiled apart, is compiled once and kept)
  --lto            optimize the program and the runtime library together when
                   linking (link-time optimization)
  -g, --debug      for debugging: no optimization, debugging information, and
                   every inline operation checking its arguments when run
  -k, --keep-c     keep the C: FILE.c, FILE-MODULE.c for each module, FILE.h
  -C, --c-only     write the C only (FILE.c and the rest); do not compile it
  -E, --expand     write each use of the program's macros and its expansion;
                   no C
  --trampoline     tail calls by trampolines, for C compilers without musttail
  --cc CC          the C compiler, with any arguments (default: $CC, or cc)
  --no-lines       no #line directives pointing to the Dylan source
  --sanitize KIND  for testing: a debug build with the sanitizers, KIND
                   address (AddressSanitizer and UndefinedBehaviorSanitizer)
                   or thread (ThreadSanitizer)
  --gc NAME        the garbage collector: mps (the default), the Memory Pool
                   System, generational and moving; or boehm, the installed
                   Boehm-Demers-Weiser collector (libgc)
  --gc-stress      for testing: a collection every DYLAN_GC_STRESS (default
                   100) allocations
  -h, --help       this
")

(defun usage-error (control &rest arguments)
  (format *error-output* "dylanc: ~?~%~a" control arguments *usage*)
  (sb-ext:exit :code 2 :abort t))

(defun parse-command-line (arguments)
  "A plist of the options in ARGUMENTS, with :FILES."
  ;; CC set but empty, or blank, is CC unset, as make's ${CC:-cc}; it may
  ;; hold arguments after the program (Bugs10 C14)
  (let ((options (list :optimize "-O2"
                       :cc (let ((cc (sb-ext:posix-getenv "CC")))
                             (if (and cc (cc-words cc)) cc "cc"))))
        (files '()))
    (loop while arguments
          do (let ((a (pop arguments)))
               (flet ((value ()
                        (or (pop arguments) (usage-error "~a needs a value." a)))
                      ;; A build has one variant: two different ones are
                      ;; refused, not the first silently dropped
                      (set-variant (variant option)
                        (let ((given (getf options :variant)))
                          (when (and given (not (eq given variant)))
                            (usage-error "~a and ~a cannot be combined."
                                         (getf options :variant-option) option))
                          (setf (getf options :variant) variant
                                (getf options :variant-option) option))))
                 (cond ((member a '("-h" "--help") :test #'string=)
                        (write-string *usage*)
                        (finish-output)   ; an error of the output's is met here
                        (sb-ext:exit :code 0))
                       ((string= a "-o") (setf (getf options :output) (value)))
                       ((member a '("-O0" "-O1" "-O2" "-O3") :test #'string=)
                        (setf (getf options :optimize) a))
                       ((string= a "-Os") (setf (getf options :size) t))
                       ((member a '("-g" "--debug") :test #'string=) (setf (getf options :debug) t))
                       ((member a '("-k" "--keep-c") :test #'string=) (setf (getf options :keep) t))
                       ((member a '("-C" "--c-only") :test #'string=) (setf (getf options :c-only) t))
                       ((member a '("-E" "--expand") :test #'string=) (setf (getf options :expand) t))
                       ((string= a "--trampoline") (setf (getf options :trampoline) t))
                       ((string= a "--lto") (setf (getf options :lto) t))
                       ((string= a "--whole") (setf (getf options :whole) t))
                       ((string= a "--cc")
                        (let ((cc (value)))
                          (unless (cc-words cc) (usage-error "--cc needs a C compiler."))
                          (setf (getf options :cc) cc)))
                       ((string= a "--no-lines") (setf (getf options :no-lines) t))
                       ((string= a "--gc-stress") (set-variant :gc-stress a))
                       ((string= a "--gc")
                        (let ((name (value)))
                          (setf (getf options :gc)
                                (cond ((string= name "boehm") :boehm)
                                      ((string= name "mps") :mps)
                                      (t (usage-error "--gc takes boehm or mps."))))))
                       ((string= a "--sanitize")
                        (let ((kind (value)))
                          (set-variant (cond ((string= kind "address") :address)
                                             ((string= kind "thread") :thread)
                                             (t (usage-error "--sanitize takes address or thread.")))
                                       (concatenate 'string a " " kind))))
                       ((and (plusp (length a)) (char= (char a 0) #\-))
                        (usage-error "unknown option ~a." a))
                       (t (push a files))))))
    (when (null files) (usage-error "no files to compile."))
    (dolist (f files)
      (let ((found (probe-file (native-pathname f))))
        (unless found (usage-error "~a does not exist." f))
        (unless (or (pathname-name found) (pathname-type found))
          (usage-error "~a is a directory, not a file." f))))
    (list* :files (nreverse files) options)))

(defun default-output (file)
  (let ((p (native-pathname file)))
    (native-name (make-pathname :type nil :defaults p))))

(defun refuse (control &rest arguments)
  "Report a command line that would destroy a file, and exit with 2."
  (format *error-output* "dylanc: ~?.~%" control arguments)
  (sb-ext:exit :code 2 :abort t))

(defun input-truenames (files)
  (mapcar (lambda (f) (probe-file (native-pathname f))) files))

(defun temporary-directory ()
  "A new, empty directory of this process's own, for the C of a build
that does not keep it, so that no file of the user's is written or
deleted but the executable."
  (let ((base (or (sb-ext:posix-getenv "TMPDIR") "/tmp")))
    (sb-ext:parse-native-namestring
     (concatenate 'string
                  (sb-posix:mkdtemp (concatenate 'string (string-right-trim "/" base)
                                                 "/dylanc-XXXXXX"))
                  "/"))))

(defun file-basename (name)
  "The last component of the file name NAME."
  (let ((slash (position #\/ name :from-end t)))
    (if slash (subseq name (1+ slash)) name)))

(defun expand-only (files)
  "Write each use of the program's macros in FILES and its expansion."
  (let* ((program (let ((*expansion-trace* *standard-output*))
                    (front-end files :library t))))
    (report-diagnostics (program-diagnostics program))
    (finish-output)
    (sb-ext:exit :code (if (program-errors program) 1 0) :abort (program-errors program))))

(defvar *c-directory* nil
  "The directory of dylanc's own that the C is written in, while it
exists.")

(defun remove-c-directory ()
  (let ((directory *c-directory*))
    (when directory
      (setf *c-directory* nil)
      (ignore-errors (sb-ext:delete-directory directory :recursive t)))))

(defvar *ending* nil
  "True once a signal has begun to end dylanc.")

(defun end-on-signals ()
  "Have SIGTERM and SIGINT end dylanc at once, with the status a shell
gives a process they end (128 plus the signal's number), as they end a
compiled program and bin/dylan: the C compiler it is running ended too,
and the directory of the C removed.  SBCL's own handlers unwind to exit,
and a second TERM arriving meanwhile (GNU timeout signals the process,
then its group) left it waiting until KILL.  The two may arrive in two
threads, the main one and SBCL's finalizer: the first ends dylanc, and the
other waits for it."
  (dolist (signal (list sb-unix:sigterm sb-unix:sigint))
    (sb-sys:enable-interrupt
     signal
     (lambda (signal info context)
       (declare (ignore info context))
       (sb-sys:without-interrupts
         (when (sb-ext:compare-and-swap (symbol-value '*ending*) nil t)
           (loop (sleep 1)))
         (let ((child *child*))
           (when child
             (ignore-errors (sb-ext:process-kill child sb-unix:sigterm :process-group))))
         (remove-c-directory)
         (sb-ext:exit :code (+ 128 signal) :abort t))))))

(defun end-if-output-failed (condition)
  "End the run with one line if CONDITION is a write to the standard
output that failed, as a program's own is reported (-h and -E write
there): not with a Lisp backtrace (Bugs11 C11)."
  (when (and (typep condition 'sb-int:simple-stream-error)
             (let ((stream (stream-error-stream condition)))
               (and (typep stream 'sb-sys:fd-stream)
                    (eql (sb-sys:fd-stream-fd stream) 1))))
    (let ((why (third (simple-condition-format-arguments condition))))
      (ignore-errors
       (format *error-output* "~&dylanc: cannot write the standard output: ~a~%"
               (if (stringp why) why "the write failed"))
       (finish-output *error-output*))
      (remove-c-directory)
      (sb-ext:exit :code 1 :abort t))))

(defun main (arguments)
  (end-on-signals)
  (unwind-protect (handler-bind ((stream-error #'end-if-output-failed))
                    (compile-command-line arguments))
    ;; Left by an internal error, which ends the run by unwinding
    (remove-c-directory)))


(defun output-problem (output c-only)
  "Why the file OUTPUT, the executable (or with C-ONLY the name the C is
written under), cannot be written, or NIL: its directory is missing, is
not a directory or cannot be written, or OUTPUT is a directory."
  (let* ((directory (directory-namestring (native-pathname output)))
         (dir (cond ((string= directory "") ".")
                    ((string= directory "/") "/")
                    (t (string-right-trim "/" directory))))
         (kind (sb-impl::native-file-kind dir t)))
    (cond ((null kind)
           ;; A missing directory, or a file named as one
           (let ((file (find-if (lambda (prefix) (eq (sb-impl::native-file-kind prefix t) :file))
                                (directory-prefixes dir))))
             (if file
                 (format nil "~a is not a directory" file)
                 (format nil "there is no directory ~a" directory))))
          ((not (eq kind :directory)) (format nil "~a is not a directory" dir))
          ((/= 0 (sb-alien:alien-funcall
                  (sb-alien:extern-alien "access" (function sb-alien:int sb-alien:c-string sb-alien:int))
                  dir 2))                ; W_OK
           (format nil "the directory ~a cannot be written" dir))
          ((and (not c-only) (eq (sb-impl::native-file-kind output t) :directory))
           "it is a directory"))))

(defun directory-prefixes (dir)
  "The leading parts of the path DIR, shortest first: a/b/c gives a, a/b
and a/b/c."
  (loop for i = (position #\/ dir :start 1) then (position #\/ dir :start (1+ i))
        collect (subseq dir 0 (or i (length dir)))
        while i))

(defun compile-command-line (arguments)
  (let* ((options (parse-command-line arguments))
         (*gc* (or (getf options :gc) *gc*))
         (files (getf options :files))
         (output (or (getf options :output) (default-output (first files))))
         (*protected-files* (input-truenames files))
         (variant (progn (when (getf options :expand) (expand-only files))
                         (getf options :variant)))
         (keep-c (or (getf options :keep) (getf options :c-only)))
         ;; The C is written beside the executable only when it is kept;
         ;; otherwise in a directory of dylanc's own, removed afterwards
         (c-directory (unless keep-c
                        (sb-sys:without-interrupts
                          (setf *c-directory* (temporary-directory)))))
         (c-file (if c-directory
                     (concatenate 'string (native-name c-directory) (file-basename output) ".c")
                     (concatenate 'string output ".c")))
         (*separate-library* (separate-library-p (getf options :size) (getf options :whole))))
    (flet ((finish (code)
             (remove-c-directory)
             (finish-output)
             (sb-ext:exit :code code :abort (/= code 0))))
      ;; An output that cannot be written -- in a directory that is not
      ;; there, is no directory or cannot be written, or is a directory
      ;; itself -- reported before the program is compiled, not by the C
      ;; compiler's linker after it (Bugs10 C13)
      (let ((problem (output-problem output (getf options :c-only))))
        (when problem
          (remove-c-directory)
          (format *error-output* "dylanc: cannot write ~a: ~a.~%" output problem)
          (finish-output *error-output*)
          (sb-ext:exit :code 2 :abort t)))
      (unless (getf options :c-only)
        (let ((existing (probe-file (native-pathname output))))
          (when (and existing (member existing *protected-files* :test #'equal))
            (remove-c-directory)
            (refuse "the executable ~a would replace the input of that name; name another with -o"
                    output))))
      (let ((c-files (handler-case
                         (let ((*debug* (or (getf options :debug)
                                            (member variant '(:address :thread))))
                               (*emit-lines* (not (getf options :no-lines))))
                           (compile-files files c-file))
                       (protected-file (e)
                         (format *error-output* "dylanc: ~a.~%" e)
                         (finish 2))
                       ;; A program nested deeper than the compiler's
                       ;; stacks, reported once they are unwound, where
                       ;; there is room to (Bugs08 C20)
                       ((or sb-kernel::control-stack-exhausted sb-kernel::binding-stack-exhausted) ()
                         (format *error-output* "dylanc: the stack is exhausted: the program nests too deeply.~%")
                         (finish 1))
                       (file-error (e)
                         (format *error-output* "dylanc: cannot write ~a.~%"
                                 (native-name (file-error-pathname e)))
                         (finish 2)))))
        (unless c-files (finish 1))
        (unless (getf options :c-only)
          (let ((ok (handler-case
                        (build-c c-files output
                                 :trampoline (getf options :trampoline)
                                 :cc (getf options :cc)
                                 :optimize (getf options :optimize)
                                 :size (getf options :size)
                                 :debug (getf options :debug)
                                 :variant variant
                                 :lto (getf options :lto))
                      (build-failure (e)
                        (format *error-output* "dylanc: ~a.~%" e)
                        :reported))))
            (unless (eq ok t)
              (unless ok (format *error-output* "dylanc: the C compiler failed.~%"))
              (finish 1))))
        (finish 0)))))

(main (rest sb-ext:*posix-argv*))
