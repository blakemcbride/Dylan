;;;; Copyright 2026 Blake McBride.  See ../LICENSE.
;;;;
;;;; The compiler's entry points:
;;;;
;;;;   (dylanc:compile-files files c-file)  Dylan source -> one C file
;;;;   (dylanc:build files executable)      ... and on to an executable
;;;;
;;;; Both answer T on success; the diagnostics are printed to
;;;; *ERROR-OUTPUT*.  BUILD runs the C compiler (CC, default "cc") on the
;;;; C file with the runtime library, which it makes first if need be.
;;;; With :TRAMPOLINE T the program and runtime use trampolines instead of
;;;; musttail for tail calls (CompilerPlan.md, Phase 4); with :SIZE T the
;;;; executable is built small (Phase 9).
;;;;
;;;; The library's C, NAME-dylan.c, is the same for most programs (Phase 9,
;;;; separate compilation), so BUILD-C compiles it once for each C
;;;; compiler and options: the object is kept in runtime/build/library/,
;;;; named for a digest of all that went into it.

(in-package #:dylan-compiler)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-md5)
  (require :sb-posix))

(defparameter *runtime-directory*
  (merge-pathnames "../runtime/" cl-user::*dylanc-directory*))

(defun report-diagnostics (diagnostics)
  (dolist (d diagnostics)
    (format *error-output* "~a~%" (diagnostic-string d))))

(defun compile-program (program c-file)
  "Generate C-FILE, and the files that go with it, for the front end's
PROGRAM.  Answer the list of C files, or NIL after reporting why not."
  (report-diagnostics (program-diagnostics program))
  (when (program-errors program)
    (return-from compile-program nil))
  (let ((*diagnostics* '()))
    (handler-case
        (let* ((modules nil)
               (text (with-output-to-string (out)
                       (setf modules (generate-c (let ((ir (lower-control (to-ir program))))
                                                   (if *separate-library* ir (shake-library ir)))
                                                 out)))))
          (write-c-program text c-file modules))
      (compile-error (e)
        (note-error e)
        (report-diagnostics *diagnostics*)
        nil))))

(defun compile-files (files c-file)
  (compile-program (front-end files :library t) c-file))

(defvar *child* nil
  "The program RUN is waiting for, if any, which a signal that ends dylanc
ends too: it runs in a process group of its own, which the signal sent to
dylanc's group does not reach.")

(defun run (program arguments)
  "Run PROGRAM; answer its exit code.  Its output goes to ours.  A program
that cannot be run is reported, and answers 127, as the shell's would; one
a signal ends is reported, and answers 128 plus the signal's number."
  (handler-case
      (let ((process (sb-sys:without-interrupts
                       (setf *child* (sb-ext:run-program program arguments
                                                         :search t :wait nil
                                                         :output *standard-output*
                                                         :error *error-output*)))))
        (unwind-protect (sb-ext:process-wait process)
          (setf *child* nil))
        (let ((code (sb-ext:process-exit-code process)))
          (cond ((eq (sb-ext:process-status process) :signaled)
                 (format *error-output* "dylanc: ~a was ended by signal ~d.~%" program code)
                 (+ 128 code))
                (t code))))
    (error (e)
      (format *error-output* "dylanc: ~a~%" e)
      127)))

(defvar *gc*
  (if (equal (sb-ext:posix-getenv "DYLAN_GC") "boehm") :boehm :mps)
  "The collector a program is built with: :MPS, the Memory Pool System
(runtime/mps), or :BOEHM, the Boehm-Demers-Weiser collector, which must be
installed.  dylanc --gc sets it; the environment variable DYLAN_GC=boehm
makes :BOEHM the default, for running the tests with it.")

(defun mps-p () (eq *gc* :mps))

(defvar *boehm-flags* '() "(which . words) for the pkg-config answers asked.")

(defun boehm-flags (which)
  "The C compiler's words for the Boehm collector: WHICH is \"--cflags\"
or \"--libs\".  pkg-config's answer for bdw-gc, which finds a collector
installed where the C compiler does not look (Homebrew's, on macOS);
without pkg-config or its answer, nothing and -lgc."
  (cdr (or (assoc which *boehm-flags* :test #'string=)
           (let* ((text (with-output-to-string (out)
                          (ignore-errors
                           (sb-ext:run-program "pkg-config" (list which "bdw-gc")
                                               :search t :output out :error nil))))
                  (words (cc-words text)))
             (first (push (cons which (or words
                                          (and (string= which "--libs") (list "-lgc"))))
                          *boehm-flags*))))))

(defparameter *variants*
  '((:gc-stress "-O2 -g -DDY_GC_STRESS")
    (:address "-O1 -g -fno-omit-frame-pointer -fsanitize=address,undefined -DDY_DEBUG")
    (:thread "-O1 -g -fsanitize=thread -DDY_DEBUG"))
  "Builds for testing (CompilerPlan.md, Phase 11), each with the C flags
of both the runtime library and the program: a collection every few
allocations; AddressSanitizer and UndefinedBehaviorSanitizer; and
ThreadSanitizer.")

(defun variant-flags (variant)
  (if variant
      (let ((entry (assoc variant *variants*)))
        (unless entry (error "No build variant ~s." variant))
        (split-words (second entry)))
      '()))

(defun split-words (string)
  (loop with start = 0
        for space = (position #\Space string :start start)
        collect (subseq string start space)
        while space
        do (setf start (1+ space))))

(defun cc-words (cc)
  "The words of CC, the C compiler's command, split at blanks as the shell
and make split $CC: a program and its arguments, such as \"ccache gcc\" or
\"gcc -m64\" (Bugs10 C14)."
  (loop with start = 0
        for word-start = (position-if-not #'blank-p cc :start start)
        while word-start
        do (setf start (or (position-if #'blank-p cc :start word-start) (length cc)))
        collect (subseq cc word-start start)))

(defun blank-p (char)
  (member char '(#\Space #\Tab #\Newline)))

(defun run-cc (cc arguments)
  "Run the C compiler CC, a command of one or more words, with ARGUMENTS."
  (let ((words (cc-words cc)))
    (run (first words) (append (rest words) arguments))))

(defun cc-directory-name (cc)
  "A directory name for builds with the C compiler CC: its words' file
names joined by -, with no character a path or make would take apart."
  (substitute-if #\_ (lambda (c) (not (or (alphanumericp c) (find c "._+-"))))
                 (format nil "~{~a~^-~}" (mapcar #'file-namestring (cc-words cc)))))

(defparameter *lto-flags* "-O2 -g -flto"
  "The C flags of the runtime library for link-time optimization.")

(define-condition build-failure (error)
  ((message :initarg :message :reader build-failure-message))
  (:report (lambda (c stream) (write-string (build-failure-message c) stream)))
  (:documentation "A part of the build that is not the program failed, as
the runtime library's: dylanc reports it plainly."))

(defun runtime-library (trampoline &key variant (cc "cc") lto)
  "The runtime library's pathname, made if it does not exist or is out of
date.  A VARIANT, or the library for link-time optimization (LTO), or one
with the Boehm collector, is made with the C compiler CC, which the
program must be compiled with too."
  (let* ((variant (or variant (and lto :lto)))
         (directory (and (or variant (not (mps-p)))
                         (format nil "build/~:[~;boehm-~]~@[~(~a~)-~]~a~:[~;-trampoline~]"
                                 (not (mps-p)) variant (cc-directory-name cc) trampoline)))
         (target (cond (directory (format nil "~a/libdylan.a" directory))
                       (trampoline "build/libdylan-trampoline.a")
                       (t "build/libdylan.a")))
         (arguments (append (list "-s" "-C" (native-name *runtime-directory*)
                                  (format nil "GC=~(~a~)" *gc*))
                            (and directory
                                 (list (format nil "VDIR=~a" directory)
                                       (format nil "VFLAGS=~{~a~^ ~}~:[~; -DDY_TRAMPOLINE~]"
                                               (cond ((eq variant :lto) (split-words *lto-flags*))
                                                     (variant (variant-flags variant))
                                                     (t (list "-O2" "-g")))
                                               trampoline)
                                       (format nil "CC=~a" cc)))
                            (list target))))
    (unless (zerop (run "make" arguments))
      (error 'build-failure :message "could not make the runtime library"))
    (merge-pathnames target *runtime-directory*)))

(defun build (files executable &key trampoline (cc "cc") (optimize "-O2") size debug variant
                                   lto c-file whole (gc *gc*))
  "Compile FILES to the EXECUTABLE.  The C goes in C-FILE, or
EXECUTABLE.c, and the files that go with it.  With :SIZE T the executable
is made small: -Os, the library compiled with the program, and the
functions and data nothing uses dropped.  With :DEBUG T it is made for
debugging: no optimization, debugging information, and every inline
operation checking its arguments.  With :LTO T the C compiler optimizes
the program and the runtime library together when linking.  With :WHOLE
T the library is compiled with the program, not apart.  VARIANT is one of
*VARIANTS*, for testing.  GC is the collector, :BOEHM or :MPS (*GC*)."
  (let* ((*gc* gc)
         (*separate-library* (separate-library-p size whole))
         (c-file (or c-file (concatenate 'string (native-name executable) ".c")))
         (c-files (let ((*debug* (or debug (member variant '(:address :thread)))))
                    (compile-files files c-file))))
    (and c-files
         (build-c c-files executable :trampoline trampoline :cc cc :optimize optimize
                                     :size size :debug (or debug (member variant '(:address :thread)))
                                     :variant variant :lto lto))))

(defun separate-library-p (size whole)
  "*SEPARATE-LIBRARY* for a build: the library is compiled apart unless
the build is for size, where the program keeps only what it uses of it,
or WHOLE."
  (and *separate-library* (not size) (not whole)))

(defun lto-p (lto debug variant)
  "Is the program to be linked with link-time optimization?  Not when
built for debugging or testing."
  (and lto (not debug) (not variant)))

(defun c-compiler-options (&key trampoline (optimize "-O2") size debug variant lto)
  (append (cond (variant (variant-flags variant))
                (debug (list "-O0" "-g" "-DDY_DEBUG"))
                (size (list "-Os" "-ffunction-sections" "-fdata-sections"
                            "-Wl,--gc-sections" "-s"))
                (t (list optimize "-g")))
          (list "-std=c11" "-pthread"
                "-Wall" "-Wno-unused-variable" "-Wno-unused-but-set-variable"
                "-Wno-unused-label"
                ;; The library's bounds checks guard each vector access;
                ;; GCC, seeing a constant vector inlined, warns of an
                ;; access the check rules out, as for (third #(1 2)
                ;; default: 5).
                "-Wno-array-bounds"
                (format nil "-I~a" (native-name (merge-pathnames "c/" *runtime-directory*))))
          (and trampoline (list "-DDY_TRAMPOLINE"))
          (if (mps-p)
              (list "-DDY_MPS"
                    (format nil "-I~a" (native-name (merge-pathnames "mps/code/" *runtime-directory*))))
              (boehm-flags "--cflags"))
          (and (lto-p lto debug variant) (list "-flto=auto"))))

(defun build-c (c-files executable &key trampoline (cc "cc") (optimize "-O2") size debug
                                        variant lto)
  "Compile and link the C-FILES (a list, or one file) of a program into
EXECUTABLE.  If *SEPARATE-LIBRARY*, as when they were made, the library's
is compiled once (LIBRARY-OBJECT)."
  (let* ((library (runtime-library trampoline :variant variant :cc cc
                                              :lto (lto-p lto debug variant)))
         (c-files (if (listp c-files) c-files (list c-files)))
         (options (c-compiler-options :trampoline trampoline :optimize optimize
                                      :size size :debug debug :variant variant
                                      :lto lto))
         (objects (mapcar (lambda (file)
                            (if (and *separate-library* (library-c-file-p file (first c-files)))
                                (library-object file cc options)
                                file))
                          c-files)))
    (and (every #'identity objects)
         (zerop (run-cc cc (append options
                                (mapcar #'native-name objects)
                                (list (native-name library))
                                (if (mps-p) '() (boehm-flags "--libs"))
                                (list "-lm" "-lpthread" "-o" (native-name executable))))))))

;;; The library's object

(defparameter *library-cache-directory*
  (merge-pathnames "build/library/" *runtime-directory*)
  "Where the objects of the library's C are kept.")

(defparameter *library-cache-size* 40
  "How many objects of the library's C are kept: the newest.")

(defparameter *library-cache-grace* 600
  "How many seconds an object of the library's C, or a C file of the
cache's, is kept after it was last written or used, whatever the size of
the cache: a build linking one runs in that time.")

(defun library-c-file-p (file main)
  "Is FILE the library's C file, of the program whose C file is MAIN?"
  (equal (pathname-name (native-pathname file))
         (pathname-name (module-c-file main "dylan"))))

(defun file-text (file)
  (with-open-file (in (native-pathname file) :external-format :latin-1)
    (let ((text (make-string (file-length in))))
      (subseq text 0 (read-sequence text in)))))

(defun replace-all (text old new)
  (with-output-to-string (out)
    (loop with start = 0
          for at = (search old text :start2 start)
          do (write-string text out :start start :end (or at (length text)))
          while at
          do (write-string new out)
             (setf start (+ at (length old))))))

(defvar *cc-versions* '() "(cc . its --version) for the C compilers asked.")

(defun cc-version (cc)
  (or (cdr (assoc cc *cc-versions* :test #'string=))
      (let ((text (with-output-to-string (out)
                    (ignore-errors
                     (let ((words (cc-words cc)))
                       (sb-ext:run-program (first words) (append (rest words) '("--version"))
                                           :search t :output out :error nil))))))
        (push (cons cc text) *cc-versions*)
        text)))

(defun library-object (c-file cc options)
  "The object of the library's C-FILE, compiled by CC with OPTIONS: kept
from a build before, or compiled now (in the cache, so that the #line
directives back to the C file stay true there).  NIL if it does not
compile."
  (let* ((self (c-name-string (native-name c-file)))
         (placeholder "\"<library>\"")
         (text (replace-all (file-text c-file) self placeholder))
         (digest (format nil "~(~{~2,'0x~}~)"
                         (coerce (sb-md5:md5sum-string
                                  (format nil "~a~%~{~a~^ ~}~%~a~%~a~%~a~%~a"
                                          cc options (cc-version cc)
                                          (file-text (merge-pathnames "c/dylan.h" *runtime-directory*))
                                          (file-text (merge-pathnames "c/primitive.h" *runtime-directory*))
                                          text)
                                  :external-format :latin-1)
                                 'list)))
         (object (merge-pathnames (format nil "~a.o" digest) *library-cache-directory*)))
    ;; An object used is marked used now, so that no build running at the
    ;; same time prunes it before this one links it
    (if (touch-file object)
        object
        ;; The C and the object are written under names of this process's
        ;; own and renamed whole, the C first, so that a build running at
        ;; the same time never compiles half a file or finds an object
        ;; without its C.  The C's #line directives name it as renamed.
        (let* ((source (make-pathname :type "c" :defaults object))
               (temporary (make-pathname :name (format nil "~a-~d" digest (sb-unix:unix-getpid))
                                         :defaults object))
               (temporary-source (make-pathname :type "c" :defaults temporary)))
          (ensure-directories-exist object)
          (with-open-file (out temporary-source :direction :output :if-exists :supersede
                                                :external-format :latin-1)
            (write-string (replace-all text placeholder (c-name-string (native-name source))) out))
          (cond ((zerop (run-cc cc (append (remove-if (lambda (o) (search "-Wl," o)) options)
                                        (list "-c" (native-name temporary-source)
                                              "-o" (native-name temporary)))))
                 (rename-file temporary-source source)
                 (rename-file temporary object)
                 (prune-library-cache)
                 object)
                (t (ignore-errors (delete-file temporary-source))
                   (ignore-errors (delete-file temporary))
                   nil))))))

(defun touch-file (file)
  "Give FILE, if it exists, the time now as its write date; true if it
does."
  (let ((now (sb-ext:get-time-of-day)))
    (ignore-errors (sb-posix:utimes (native-name file) now now) t)))

(defun prune-library-cache ()
  "Keep the newest *LIBRARY-CACHE-SIZE* objects in the cache, and their C,
and any written or used in the last *LIBRARY-CACHE-GRACE* seconds; and
delete the C left without an object (by a build killed while it
compiled) after a day."
  (let ((objects (sort (directory (merge-pathnames "*.o" *library-cache-directory*))
                       #'> :key #'file-write-date)))
    (flet ((stale-p (file seconds)
             ;; Its date read again: another build may have used it since
             (let ((date (ignore-errors (file-write-date file))))
               (and date (< date (- (get-universal-time) seconds))))))
      (dolist (old (nthcdr *library-cache-size* objects))
        (when (stale-p old *library-cache-grace*)
          (ignore-errors (delete-file old))
          (ignore-errors (delete-file (make-pathname :type "c" :defaults old)))))
      (dolist (c (directory (merge-pathnames "*.c" *library-cache-directory*)))
        ;; A day: a build may be compiling it still
        (when (and (not (probe-file (make-pathname :type "o" :defaults c)))
                   (stale-p c (* 24 3600)))
          (ignore-errors (delete-file c)))))))
