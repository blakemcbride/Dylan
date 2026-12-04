;;;; Copyright 2026 Blake McBride.  See ../LICENSE.
;;;;
;;;; Build bin/dylan, the Common Lisp implementation, which starts in the
;;;; read-eval-print loop: the executable bin/dylan-image and the script
;;;; bin/dylan that starts it (on Windows, the executable bin/dylan.exe):
;;;;
;;;;     sbcl --script src/build-dylan.lisp      (or: make)

(in-package #:cl-user)

;;; A control stack of 1 GB for each thread, the main one too, in place of
;;; SBCL's 2 MB, which ends a recursion some 15,000 calls deep: deep
;;; recursions run as deep as compiled ones.  And a heap of 16 GB at least,
;;; in place of SBCL's usual 1 GB, which a list of 40 million elements
;;; fills: large programs run as compiled ones do, up to the soft limit of
;;; 2/5 of it (compat.lisp).  Only the part used of either is memory; the
;;; rest is address space.  The executable keeps the
;;; sizes of the SBCL that builds it, so the build runs again in one
;;; started with them.
(let ((stack (* 1024 1024 1024))
      (heap (max (sb-ext:dynamic-space-size) (* 16 1024 1024 1024))))
  (when (or (< (extern-alien "thread_control_stack_size" unsigned-long) stack)
            (< (sb-ext:dynamic-space-size) heap))
    (sb-ext:exit
     :code (sb-ext:process-exit-code
            (sb-ext:run-program
             sb-ext:*runtime-pathname*
             (list "--control-stack-size" (format nil "~dMB" (floor stack (* 1024 1024)))
                   "--dynamic-space-size" (format nil "~dMB" (floor heap (* 1024 1024)))
                   "--script" (sb-ext:native-namestring *load-truename*))
             :input t :output t :error t))
     :abort t)))

(let ((*standard-output* (make-broadcast-stream)))
  (load (merge-pathnames "load-dylan.lisp" *load-truename*)))

(defun dylan-main ()
  "The executable's entry: a read-eval-print loop, then exit.  The
debugger's ABORT, or an interrupt while reading, starts the loop again.
Reading a file, not a terminal, there is no debugger: an unhandled error
ends the run with status 1 (DYLAN::*BATCH*).  The one argument
bin/dylan takes, a file, is read as if it were the standard input; any
other arguments are refused with a usage message."
  ;; From here, the debugger takes the errors the loop does not trap
  ;; (STARTING-FAILED had them while SBCL started).
  (setf sb-ext:*invoke-debugger-hook* nil)
  ;; Writing to a closed pipe ends the run, as it ends a compiled program,
  ;; not in an error reported on the same output.
  (sb-sys:enable-interrupt sb-unix:sigpipe :default)
  ;; SIGTERM ends the run at once, as it ends a compiled program (status
  ;; 143), even in the middle of a computation: SBCL's handler unwinds to
  ;; exit, and a second TERM arriving meanwhile (GNU timeout signals the
  ;; process, then its group) left it waiting on a lock for ever.
  (sb-sys:enable-interrupt sb-unix:sigterm :default)
  ;; A full heap is reported as "out of memory" and ends the run, as in a
  ;; compiled program, not in SBCL's monitor (compat.lisp).
  (dylan::implementation-specific/limit-heap)
  (let* ((arguments (let ((given (rest sb-ext:*posix-argv*)))
                      ;; What bin/dylan puts after the runtime's options
                      (if (equal (first given) "--end-runtime-options")
                          (rest given)
                          given)))
         (file (and arguments (null (rest arguments))
                    (plusp (length (first arguments)))
                    (not (eql (char (first arguments) 0) #\-))
                    (first arguments)))
         (in (and file (open-source-file file))))
    (cond ((null arguments)
           ;; A file or a pipe, which no one at a terminal waits to type
           ;; into, may begin with a byte-order mark
           (unless (eql 1 (sb-unix:unix-isatty 0))
             (dylan::skip-byte-order-mark *standard-input*))
           (let ((*standard-input* (dylan::make-pushback-stream *standard-input*)))
             (run-loop (not (eql 1 (sb-unix:unix-isatty 0))))))
          (in
           (with-open-stream (in in)
             (let ((*standard-input* in))
               (run-loop t))))
          (t
           (when file
             (format *error-output* "dylan: cannot read ~a~%" file))
           (format *error-output* "usage: dylan [file.dyl]~%~:
  With no file, the read-eval-print loop reads the standard input.~%")
           (finish-output *error-output*)
           (sb-ext:exit :code 2 :abort t)))))

(defun open-source-file (file)
  "A stream on FILE, the name the system knows it by (a *, ? or [ in it is
no wildcard), read as UTF-8 with a byte that cannot be read so read as
U+FFFD, as the standard input and dylanc read it; or NIL if FILE is no
file this process can read."
  (let* ((path (sb-ext:parse-native-namestring file))
         (found (ignore-errors (probe-file path))))
    (and found
         (pathname-name found)
         (handler-case (let ((in (open path :external-format '(:utf-8 :replacement #\ufffd))))
                         (dylan::skip-byte-order-mark in)
                         in)
           (file-error () nil)))))

(defun run-loop (batch)
  "The read-eval-print loop on the standard input; BATCH: there is no one
at a terminal to use the debugger."
  (when batch
    (setf dylan::*batch* t
          sb-ext:*invoke-debugger-hook* #'dylan::end-batch-run)
    ;; A file's modules are defined before its first form runs, as the
    ;; compiler to C defines a program's (chapter 12): the file named, or
    ;; the standard input if it is a file.
    (dylan::predefine-file-modules (if (typep *standard-input* 'file-stream)
                                       *standard-input*
                                       sb-sys:*stdin*))
    ;; A file's header names the module its forms are compiled in
    (multiple-value-bind (module rest) (dylan::read-stream-header *standard-input*)
      (setf *standard-input* rest)
      (when module (dylan::in-module module))))
  (loop
    (with-simple-restart (abort "Return to the Dylan read-eval-print loop.")
      (dylan:rep)
      (terpri)
      (finish-output)
      (sb-ext:exit :code 0))))

(defun starting-failed (condition hook)
  "The debugger's hook while SBCL starts the image, before DYLAN-MAIN: an
error there -- no room in a limited address space for the stack of
SBCL's finalizer thread, say -- ends the run with a message and status
1, not in a debugger waiting on the standard input (Bugs10 L1)."
  (declare (ignore hook))
  (ignore-errors
   (format *error-output* "~&dylan: cannot start: ~a~%" condition)
   (finish-output *error-output*))
  (sb-ext:exit :code 1 :abort t))

(defparameter *launcher*
  "#!/bin/sh
# bin/dylan, written by src/build-dylan.lisp (make): the Common Lisp
# implementation, bin/dylan-image.  The image reserves address space for
# a heap of 16 GB and a stack of 1 GB.  Under a smaller limit on the
# address space (ulimit -v) it is started with a heap and a stack that
# fit, half and an eighth of the limit, as a compiled program sizes its
# heap to the limit.  SBCL's finalizer thread takes a stack of that size
# too, so the limit must be 1152 MB at least.
# Its directory is found through any links to it a link at a time, by
# readlink without -f, which older macOS lacks.
self=$0
while [ -h \"$self\" ]; do
    link=$(readlink \"$self\")
    case $link in
        /*) self=$link ;;
        *) self=$(dirname \"$self\")/$link ;;
    esac
done
here=$(cd \"$(dirname \"$self\")\" && pwd)
image=\"$here/dylan-image\"
limit=$(ulimit -v 2>/dev/null)
case $limit in
    ''|unlimited) exec \"$image\" --end-runtime-options \"$@\" ;;
esac
mb=$((limit / 1024))
if [ \"$mb\" -lt 1152 ]; then
    echo \"dylan: the address space allowed (ulimit -v) is $mb MB; dylan needs 1152 MB at least\" >&2
    exit 2
fi
heap=$((mb / 2)); [ \"$heap\" -gt 16384 ] && heap=16384
stack=$((mb / 8)); [ \"$stack\" -gt 1024 ] && stack=1024
exec \"$image\" --dynamic-space-size \"${heap}MB\" --control-stack-size \"${stack}MB\" \\
    --end-runtime-options \"$@\"
"
  "bin/dylan where there is a shell: it starts the image (Bugs09 L2).")

;;; Where there is a shell, the image is bin/dylan-image and bin/dylan the
;;; script that starts it, so that it can be given a smaller heap and
;;; stack under a limit on the address space, which an executable that
;;; cannot reserve its spaces cannot report; on Windows, which has no such
;;; limit, the image is bin/dylan.exe itself.
(let* ((bin (append (butlast (pathname-directory *load-truename*)) '("bin")))
       (executable (make-pathname :directory bin
                                  :name #+win32 "dylan" #-win32 "dylan-image"
                                  :type #+win32 "exe" #-win32 nil
                                  :defaults *load-truename*)))
  (ensure-directories-exist executable)
  #-win32
  (let ((launcher (make-pathname :directory bin :name "dylan" :type nil
                                 :defaults *load-truename*)))
    (format t "~&;Writing ~a~%" (namestring (translate-logical-pathname launcher)))
    (with-open-file (out launcher :direction :output :if-exists :supersede)
      (write-string *launcher* out))
    (sb-ext:run-program "chmod" (list "755" (sb-ext:native-namestring launcher))
                        :search t))
  (format t "~&;Writing ~a~%" (namestring (translate-logical-pathname executable)))
  (finish-output)
  ;; --script turned the debugger off; the loop needs it for the errors
  ;; Dylan code does not trap.
  (sb-ext:enable-debugger)
  (setf sb-ext:*invoke-debugger-hook* 'starting-failed)
  ;; :SAVE-RUNTIME-OPTIONS keeps this one's heap and stack sizes (above).
  ;; :ACCEPT-RUNTIME-OPTIONS lets bin/dylan give others, before
  ;; --end-runtime-options, after which the runtime takes nothing of the
  ;; command line for its own.
  (sb-ext:save-lisp-and-die executable
                            :executable t
                            :toplevel #'dylan-main
                            :save-runtime-options #+win32 t #-win32 :accept-runtime-options))
